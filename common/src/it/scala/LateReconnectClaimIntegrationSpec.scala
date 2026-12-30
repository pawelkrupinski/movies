package services

import java.util.concurrent.atomic.AtomicReference
import tools.SpecTimeouts

import models.Country
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Seconds, Span}

import java.net.URI
import org.mongodb.scala.SingleObservableFuture
import scala.concurrent.duration.*

/** A worker whose Mongo is UNREACHABLE at boot starts degraded and reconnects in the
 *  background. That reconnect must claim the database for the worker's country before it
 *  publishes the database to anything that writes: a German worker whose `MONGODB_DB`
 *  names Poland's database must stay degraded rather than start writing into it, and a
 *  worker on its own database must still recover (the positive control).
 *
 *  "Unreachable, then reachable" is a forwarder to the test Mongo that is severed at boot (every
 *  connection reset, as from a dead primary) and restored once the connection is degraded. */
class LateReconnectClaimIntegrationSpec extends AnyFlatSpec with Matchers with Eventually with tools.IntegrationMongoSuite {

  /** The default tuning with a connect probe waiting `wait`. */
  private def probing(wait: FiniteDuration): settings.MongoTuning =
    settings.MongoTuning.Default.copy(probeTimeout = settings.MongoProbeTimeout(wait))

  /** `db` over the live test Mongo, its connect probe waiting `wait`. */
  private def reaching(db: org.mongodb.scala.MongoDatabase, wait: FiniteDuration): settings.MongoConnectionSettings =
    settings.MongoConnectionSettings(Some(mongoTarget.uri), settings.MongoDatabaseName(db.name), probing(wait))

  private val target   = URI.create(mongoTarget.uri.value.replace("mongodb://", "http://"))
  private val patience = PatienceConfig(timeout = SpecTimeouts.Settle, interval = Span(1, Seconds))

  "a reconnect after an unreachable boot" should "claim the database before publishing it, and refuse another country's" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "late-reconnect-claim") { db =>
      new DatabaseOwner(db).claim(Country.Poland)
      // Severed from the start: the port is the forwarder's own and held throughout, so nothing else on
      // the machine can take it between "unreachable" and "reachable".
      val forwarder = tools.TcpForwarder.start(target.getHost, target.getPort)
      forwarder.sever()
      val via  = s"mongodb://127.0.0.1:${forwarder.port}/?directConnection=true&connectTimeoutMS=300"
      def open(country: Country) = new MongoConnection(settings.MongoConnectionSettings(Some(settings.MongoUri(via)), settings.MongoDatabaseName(db.name), probing(2.seconds), Some(settings.MongoServerSelectionTimeout(500.millis))), services.MongoRequirement.Required,
        onConnected = services.DatabaseOwner.claimFor(country))
      val german = open(Country.Germany)
      val polish = open(Country.Poland)
      german.database shouldBe None
      polish.database shouldBe None
      polish.boundDegraded shouldBe true
      polish.restartRequired shouldBe false   // still down: alive, so an outage is no crash loop
      forwarder.restore()
      try {
        eventually(polish.database should not be empty)(using patience, implicitly)
        german.database shouldBe None
        new DatabaseOwner(db).owner() shouldBe Some(Country.Poland.code)
        // Everything wired at boot holds the degraded `None`: only a restart rebinds it.
        polish.restartRequired shouldBe true
        german.restartRequired shouldBe false
        // A LIVE boot: its probe (a count, then the claim) gets one operation's bound, not the severed connections' 2 s,
        // which a loaded 4-CPU runner overran and so bound it degraded (measure run 4051).
        val bootedLive = new MongoConnection(reaching(db, SpecTimeouts.Io), services.MongoRequirement.Required, onConnected = services.DatabaseOwner.claimFor(Country.Poland))
        try { bootedLive.boundDegraded shouldBe false; bootedLive.restartRequired shouldBe false } finally bootedLive.close()
      } finally { german.close(); polish.close(); forwarder.close() }
    }

  // The ERROR an operator acts on (infra's WorkerErrorLogRate): the process is up but will never read or write this database.
  "a reconnect refused by another country's claim" should "log that it stays degraded at ERROR" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "late-reconnect-refused-log") { db =>
      val attempts = new java.util.concurrent.atomic.AtomicInteger(0)
      val lines = _root_.tools.LogCapture.errorsAwaiting("services.MongoConnection", count = 2) {
        val connection = new MongoConnection(reaching(db, 2.seconds), services.MongoRequirement.Required,
          onConnected = _ =>
            if attempts.incrementAndGet() == 1 then throw new com.mongodb.MongoTimeoutException("unreachable at boot")
            else {
              // As a close landing just now interrupts it: closing the refused client then fails, and must not hide the refusal.
              Thread.currentThread.interrupt()
              throw new DatabaseOwnershipConflict("owned by pl")
            })
        try eventually(attempts.get should be >= 2)(using patience, implicitly) finally connection.close()
      }
      lines.map(_.takeWhile(_ != '(')) shouldBe Seq(s"MongoConnection to ${db.name} is UNREACHABLE ", s"MongoConnection to ${db.name} reconnected but was REFUSED ")
      lines(1) should endWith ("(owned by pl) — staying degraded, nothing will be read from or written to it.")
    }

  // Giving up is for the ownership refusal alone. Every other non-transient failure — an auth
  // error mid role change, a command error — also ended the reconnect for good, leaving the
  // process degraded until something restarted it.
  "a reconnect that meets a failure other than another country's claim" should "keep retrying and recover" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "late-reconnect-retry") { db =>
      val attempts = new java.util.concurrent.atomic.AtomicInteger(0)
      val connection = new MongoConnection(reaching(db, 2.seconds), services.MongoRequirement.Required,
        onConnected = _ => attempts.incrementAndGet() match {
          case 1 => throw new com.mongodb.MongoTimeoutException("unreachable at boot")
          case 2 => throw new IllegalArgumentException("refused once, for a reason no claim gave")
          case _ => ()
        })
      try {
        connection.database shouldBe None
        eventually(connection.database should not be empty)(using PatienceConfig(SpecTimeouts.Settle, Span(1, Seconds)), implicitly)
      } finally connection.close()
    }

  // The worker's fleet database (its host pace, its OMDb budget, the Facebook re-scrapes) was opened
  // Optional: one probe timing out at boot left it disabled for the process's life, the pace and the
  // budget silently per-process. Wanted reconnects it, asks for the restart that rebinds them, and
  // still never refuses the boot.
  "a wanted connection unreachable at boot" should "reconnect in the background and then ask for a restart" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "late-reconnect-wanted") { db =>
      val attempts = new java.util.concurrent.atomic.AtomicInteger(0)
      val connection = new MongoConnection(reaching(db, 2.seconds), services.MongoRequirement.Wanted,
        onConnected = _ => if attempts.incrementAndGet() == 1 then throw new com.mongodb.MongoTimeoutException("unreachable at boot"))
      try {
        connection.database shouldBe None
        connection.boundDegraded shouldBe true
        eventually(connection.database should not be empty)(using PatienceConfig(SpecTimeouts.Settle, Span(1, Seconds)), implicitly)
        connection.restartRequired shouldBe true
      } finally connection.close()
      val misconfigured = new MongoConnection(reaching(db, 2.seconds), services.MongoRequirement.Wanted,
        onConnected = _ => throw new IllegalArgumentException("not a reachability failure"))
      try { misconfigured.database shouldBe None; misconfigured.boundDegraded shouldBe false } finally misconfigured.close()
    }

  // A connection bound to a SHARED client does not own it (the worker closes it once, after
  // every borrowing connection). A close landing while the reconnect's probe was in flight
  // made the reconnect close "its" client — the shared one, under every other country.
  "a reconnect that finds its connection closed" should "leave a shared client it does not own open" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "late-reconnect-shared") { db =>
      val shared   = org.mongodb.scala.MongoClient(mongoTarget.uri.value)
      val attempts = new java.util.concurrent.atomic.AtomicInteger(0)
      val probed   = new java.util.concurrent.CountDownLatch(1)
      // The reconnect attempt's own end: it returns once it has seen the close, after its publish step.
      val finished = new java.util.concurrent.CountDownLatch(1)
      val connection = new AtomicReference[MongoConnection](null)
      try {
        connection.set(new MongoConnection(reaching(db, 2.seconds), services.MongoRequirement.Required,
          sharedClient = Some(shared),
          threadPools = tools.SpecThreadPools.scheduling(new java.util.concurrent.ScheduledThreadPoolExecutor(1) {
            override def schedule(command: Runnable, delay: Long, unit: java.util.concurrent.TimeUnit): java.util.concurrent.ScheduledFuture[?] =
              super.schedule((() => try command.run() finally finished.countDown()): Runnable, delay, unit)
          }),
          onConnected = _ =>
            if attempts.incrementAndGet() == 1 then throw new com.mongodb.MongoTimeoutException("unreachable at boot")
            else { connection.get.close(); probed.countDown() }))   // the owner closes it mid-probe
        connection.get.database shouldBe None
        probed.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
        // Waited for, never guessed at: before the step ends the shared client is open whatever the step does.
        withClue("the reconnect never finished its step: ")(finished.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true)
        connection.get.database shouldBe None
        noException should be thrownBy
          scala.concurrent.Await.result(shared.getDatabase(db.name).getCollection("movies").countDocuments().toFuture(), SpecTimeouts.Io)
      } finally shared.close()
    }
}
