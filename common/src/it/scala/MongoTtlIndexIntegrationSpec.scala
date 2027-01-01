package integration

import tools.{MongoTtlIndex, SpecTimeouts, TtlIndexMismatches}

import com.mongodb.event.CommandStartedEvent
import com.mongodb.connection.{ClusterId, ConnectionDescription, ServerId}
import com.mongodb.ServerAddress
import java.util.concurrent.ConcurrentHashMap
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.model.Indexes
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.concurrent.Eventually
import org.scalatest.time.{Millis, Span}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.UptimeMonitor

import java.util.concurrent.TimeUnit
import scala.concurrent.Await
import scala.jdk.CollectionConverters.*

/**
 * Live test of `tools.MongoTtlIndex` against a real mongod, because the whole
 * point of it is WHICH COMMANDS IT SENDS — and the driver only names those against
 * a server.
 *
 * The load-bearing case is `sends no collMod when the expiry already matches`. The
 * code this replaced fired `collMod` on every construction and swallowed the
 * result at `debug`; against a local throwaway mongod (no auth, so the test user
 * may do anything) that succeeded and looked fine, while in production
 * the app's Mongo user holds `readWrite`, which does not carry `collMod`, so every one
 * came back `Unauthorized` and counted as a mongod user assert. A command counter
 * is what separates those two worlds: the old behaviour sends one command per
 * boot regardless, the new one sends none once the index agrees.
 */
class MongoTtlIndexIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with Eventually with tools.IntegrationMongoSuite {

  /** This spec's own mismatch set — the tests that assert on it build a fresh one. */
  private val mismatches = new TtlIndexMismatches

  /** Distinct logical operations the driver issued, by command name — keyed by
   *  `operationId`, NOT counted per wire message. `createIndexes`/`dropIndexes`
   *  have been retryable writes since MongoDB 4.4, and `itAll` runs every `it`
   *  suite against ONE shared mongod in parallel: a `createIndex` here can hit a
   *  `WriteConflict` from some unrelated suite's concurrent DDL against the same
   *  storage-engine catalog, and the driver retries it once, unprompted. That
   *  retry reuses the same `operationId` and gets a fresh `requestId` — it is
   *  the same driver behaviour `RetryWithBackoff`'s own retries produce at the
   *  application level, just one layer down. A counter keyed by `requestId` (or
   *  unkeyed, as this used to be) mistakes that retry for `MongoTtlIndex` having
   *  sent a second command, which is exactly the false positive that failed this
   *  spec's "ignore a compound index" case under CI's contention and nowhere
   *  else. */
  private val commands = new ConcurrentHashMap[String, java.util.concurrent.ConcurrentHashMap.KeySetView[java.lang.Long, java.lang.Boolean]]()

  private val listener = tools.ListeningMongo.onStarted { event =>
    commands.computeIfAbsent(event.getCommandName, _ => java.util.concurrent.ConcurrentHashMap.newKeySet[java.lang.Long]())
      .add(event.getOperationId)
    ()
  }

  private val client = tools.ListeningMongo.client(mongoTarget, listener)

  // A database of its own (named per suite, since this client needs the listener above),
  // dropped whole in `afterAll` — including the `uptimeBuckets` the UptimeMonitor case drops
  // and re-creates, which in the shared database belonged to every other suite too.
  private val database: MongoDatabase = client.getDatabase(tools.IntegrationCorpusDatabase.named(mongoTarget, "ttl-index"))

  private def sent(command: String): Int = Option(commands.get(command)).map(_.size()).getOrElse(0)
  private def forget(): Unit            = commands.clear()

  /** A fresh sentinel collection per case, so one case's index can never decide
   *  another's starting state. Dropped in `afterAll` with the database. */
  private def sentinel(name: String): MongoCollection[Document] = {
    val collectionName = s"__integration_test_ttl_$name"
    val collection = database.getCollection[Document](collectionName)
    Await.ready(collection.drop().toFuture(), SpecTimeouts.Io)
    // A collection has to EXIST before listIndexes or dropIndex address anything.
    Await.result(database.createCollection(collectionName).toFuture(), SpecTimeouts.Io)
    collection
  }

  private def expiryOf(collection: MongoCollection[Document], field: String): Option[Long] =
    Await.result(collection.listIndexes().toFuture(), SpecTimeouts.Io)
      .find(_.get("key").exists(_.asDocument().containsKey(field)))
      .flatMap(_.get("expireAfterSeconds")).map(_.asNumber().longValue())

  override protected def afterAll(): Unit = try {
    try Await.ready(database.drop().toFuture(), SpecTimeouts.Io) finally client.close()
  } finally super.afterAll()

  "MongoTtlIndex.reconcile" should "create the TTL index when the collection has none" in {
    val collection = sentinel("create")
    forget()

    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)

    expiryOf(collection, "at") shouldBe Some(86400L)
    sent("createIndexes") shouldBe 1
    // Nothing to reconcile on a collection that had no index — asking mongod to
    // alter one would be a command that can only fail.
    sent("collMod") shouldBe 0
  }

  it should "send no collMod when the expiry already matches" in {
    val collection = sentinel("agrees")
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)
    expiryOf(collection, "at") shouldBe Some(86400L)

    // Second call is the one under test: this is what every pod boot after the
    // first does, and it is where the ~300 rejected commands per rollout came from.
    forget()
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)

    sent("listIndexes") shouldBe 1
    sent("collMod") shouldBe 0
    sent("createIndexes") shouldBe 0
    expiryOf(collection, "at") shouldBe Some(86400L)
  }

  it should "reconcile an existing index whose expiry disagrees, by REBUILDING it" in {
    val collection = sentinel("disagrees")
    Await.result(collection.createIndex(
      Indexes.ascending("at"),
      new com.mongodb.client.model.IndexOptions().expireAfter(100L, TimeUnit.SECONDS)
    ).toFuture(), SpecTimeouts.Io)
    expiryOf(collection, "at") shouldBe Some(100L)

    forget()
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)

    expiryOf(collection, "at") shouldBe Some(86400L)
    // DROP THEN CREATE, NOT collMod. `readWrite` carries dropIndex and createIndex and
    // not collMod (asked of the server: db.getRole("readWrite", {showPrivileges:true})),
    // so the rebuild is the only reconciliation the app's Mongo user can perform itself. A spec
    // that accepted a collMod here would pass locally — where the test user is
    // unrestricted — and describe something production cannot do.
    withClue("the reconciler used collMod, which the app's Mongo user is not authorised for: ")(sent("collMod") shouldBe 0)
    sent("dropIndexes")  shouldBe 1
    sent("createIndexes") shouldBe 1
    // The read-back after the rebuild is what would catch a drop that succeeded and a
    // create that did not, so a reconciled index must leave nothing outstanding.
    mismatches.names should not contain collection.namespace.getCollectionName
  }

  // The read accepts any single-field index on the field, so the drop must name the index it read:
  // dropped by an ascending key spec, a descending one (or any whose key spec differs) is "not
  // found", and the index stays wrong while the gauge reports it.
  it should "rebuild a disagreeing index whose key spec is not the ascending one, by its name" in {
    val collection = sentinel("descending")
    val local      = new TtlIndexMismatches
    Await.result(collection.createIndex(
      Indexes.descending("at"),
      new com.mongodb.client.model.IndexOptions().name("at_ttl_custom").expireAfter(100L, TimeUnit.SECONDS)
    ).toFuture(), SpecTimeouts.Io)

    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", local)

    expiryOf(collection, "at") shouldBe Some(86400L)
    local.names shouldBe empty
  }

  it should "report a mismatch when the index cannot be reconciled at all" in {
    // A collection that does not exist and cannot be created is the only way to reach
    // the un-reconcilable branch without a restricted user: an invalid collection name
    // fails both the read and the create.
    val collection = database.getCollection[Document]("__integration_test_ttl_$bad$name")
    val mismatches = new TtlIndexMismatches
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)
    // BY NAMESPACE, NOT BY COLLECTION NAME. A worker JVM builds one wiring per country and
    // every country owns a collection of each name, so a bare name is not an identity: one
    // country reconciling its copy would clear another country's record of a broken one.
    mismatches.names should contain (collection.namespace.getFullName)
    mismatches.count should be > 0
  }

  /** WHAT THE REGISTER IS KEYED BY, which is the whole reason the gauge can be trusted.
   *  A worker JVM builds one wiring per country in `KINOWO_COUNTRIES`, and every country
   *  owns an `uptimeBuckets`, a `resolve_*` and a `detailCache-*` of its own. Keyed by the
   *  bare collection name, one country reconciling its copy clears another country's record
   *  of a broken one — the gauge falls to zero with the index still wrong. The collision
   *  itself is exercised in `TtlIndexMetricsSpec`; what this pins is that `reconcile`
   *  supplies a namespace rather than a name, which is what makes the two distinguishable. */
  it should "record a mismatch under its full namespace, not the bare collection name" in {
    val collection = database.getCollection[Document]("__integration_test_ttl_$clash$")
    val mismatches = new TtlIndexMismatches
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)
    mismatches.names should contain (s"${database.name}.__integration_test_ttl_$$clash$$")
    mismatches.names should not contain "__integration_test_ttl_$clash$"
  }

  // The three ERRORs below are the ones infra's WorkerErrorLogRate pages on: a collection that is no longer reaped (or has no TTL
  // index at all) grows without bound, and someone must fix the index by hand. Each is driven through the real server's refusal.
  private def errorsOf(body: => Unit): Seq[String] = _root_.tools.LogCapture.errorsThisThread("tools.MongoTtlIndex")(body)

  private def ttlOptions(seconds: Long) = new com.mongodb.client.model.IndexOptions().expireAfter(seconds, TimeUnit.SECONDS)

  it should "log at ERROR, and record a mismatch, when the missing TTL index cannot be created" in {
    // A plain index on the field is no TTL index (so the read says "absent"), yet the TTL one has the same default name and the server refuses it.
    val collection = sentinel("create-conflict")
    Await.result(collection.createIndex(Indexes.ascending("at")).toFuture(), SpecTimeouts.Io)
    val local = new TtlIndexMismatches
    val lines = errorsOf(MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", local))
    lines should have size 1
    lines.head should startWith ("spec: __integration_test_ttl_create-conflict has no TTL index on `at` and one could not be created: ")
    local.names should contain (collection.namespace.getFullName)
  }

  it should "log at ERROR, and record a mismatch, when the rebuild's create is refused after the drop" in {
    // The disagreeing one is the descending index (read first); once it is dropped, the ascending TTL index
    // beside it conflicts with the one the rebuild creates.
    val collection = sentinel("rebuild-refused")
    Await.result(collection.createIndex(Indexes.descending("at"), ttlOptions(100L).name("first")).toFuture(), SpecTimeouts.Io)
    Await.result(collection.createIndex(Indexes.ascending("at"), ttlOptions(100L).name("second")).toFuture(), SpecTimeouts.Io)
    val local = new TtlIndexMismatches
    val lines = errorsOf(MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", local))
    lines should have size 1
    lines.head should startWith ("spec: __integration_test_ttl_rebuild-refused TTL index on `at` could not be rebuilt to 86400s: ")
    local.names should contain (collection.namespace.getFullName)
  }

  it should "log at ERROR, and record a mismatch, when the read-back after a rebuild still disagrees" in {
    // Two single-field TTL indexes on the field: the rebuild fixes the first read, the read-back then meets the other one.
    val collection = sentinel("read-back")
    Await.result(collection.createIndex(Indexes.ascending("at"), ttlOptions(100L).name("first")).toFuture(), SpecTimeouts.Io)
    Await.result(collection.createIndex(Indexes.descending("at"), ttlOptions(100L).name("second")).toFuture(), SpecTimeouts.Io)
    val local = new TtlIndexMismatches
    val lines = errorsOf(MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", local))
    lines should have size 1
    lines.head should startWith ("spec: __integration_test_ttl_read-back TTL index on `at` reads back as 100 after a rebuild to 86400s")
    local.names should contain (collection.namespace.getFullName)
  }

  /** THE READ TIER MUST NOT DROP AN INDEX THE WRITER DEPENDS ON. Both tiers write
   *  `uptimeBuckets` and both authenticate as the app's Mongo user, so "it cannot" was never true —
   *  it is a choice this code has to make. `ensure` makes it: create when absent, report
   *  when it disagrees, never rebuild. Asserted beside `reconcile` on the SAME starting
   *  state, because the difference between them is the whole point. */
  it should "leave a disagreeing index alone under `ensure`, where `reconcile` would rebuild it" in {
    val collection = sentinel("ensure")
    Await.result(collection.createIndex(
      Indexes.ascending("at"),
      new com.mongodb.client.model.IndexOptions().expireAfter(100L, TimeUnit.SECONDS)
    ).toFuture(), SpecTimeouts.Io)

    forget()
    MongoTtlIndex.ensure(collection, "at", 86400L, "spec")

    withClue("the read tier dropped an index it does not own: ")(sent("dropIndexes") shouldBe 0)
    sent("createIndexes") shouldBe 0
    withClue("the read tier changed an expiry it does not own: ")(expiryOf(collection, "at") shouldBe Some(100L))
    // And it does not raise the gauge: the owner is what reports, or the same index would be
    // counted once per process that noticed it.
    mismatches.names should not contain collection.namespace.getFullName

    // The owner, on the identical state, does rebuild it.
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)
    expiryOf(collection, "at") shouldBe Some(86400L)
  }

  it should "still create a missing index under `ensure`, so a cold collection is not left unreaped" in {
    val collection = sentinel("ensure-cold")
    forget()
    MongoTtlIndex.ensure(collection, "at", 86400L, "spec")
    expiryOf(collection, "at") shouldBe Some(86400L)
    sent("dropIndexes") shouldBe 0
  }

  it should "change nothing under `ensure` when the index already agrees" in {
    val collection = sentinel("ensure-agrees")
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)

    forget()
    MongoTtlIndex.ensure(collection, "at", 86400L, "spec")

    sent("createIndexes") shouldBe 0
    sent("dropIndexes") shouldBe 0
    expiryOf(collection, "at") shouldBe Some(86400L)
  }

  it should "leave the index as it is under `ensure` when the server cannot list the indexes" in {
    val collection = sentinel("ensure-unreadable")
    Await.result(collection.createIndex(
      Indexes.ascending("at"),
      new com.mongodb.client.model.IndexOptions().expireAfter(100L, TimeUnit.SECONDS)
    ).toFuture(), SpecTimeouts.Io)

    _root_.tools.FaultyDatabase.over(mongoTarget.uri.value, database.name, _ == "listIndexes", new com.mongodb.MongoException("listIndexes boom")) { faulty =>
      MongoTtlIndex.ensure(faulty.getCollection[Document](collection.namespace.getCollectionName), "at", 86400L, "spec")
    }

    expiryOf(collection, "at") shouldBe Some(100L)
  }

  /** A create the server refuses (a plain index on the field, which a TTL one cannot sit beside) is the owner's to fix on its
   *  own construction -- its failure there is `reconcile`'s ERROR and the mismatch gauge -- so the read tier's `ensure`
   *  never logs it at ERROR, and never raises the gauge. `ensure` runs once per process, so there is no retry run to give up on. */
  // Kept log assertion: an ERROR here would be counted by infra's WorkerErrorLogRate / WebErrorLogRate alerts, so it must never be ERROR.
  it should "not log a create `ensure` could not make at ERROR, nor raise the gauge" in {
    val collection = sentinel("ensure-conflict")
    Await.result(collection.createIndex(Indexes.ascending("at")).toFuture(), SpecTimeouts.Io)
    val logged = _root_.tools.LogCapture.thisThread("tools.MongoTtlIndex") {
      MongoTtlIndex.ensure(collection, "at", 86400L, "spec")
    }
    logged.filter(_.getLevel == ch.qos.logback.classic.Level.ERROR) shouldBe empty
    mismatches.names should not contain collection.namespace.getFullName
  }

  /** THE WIRING RULE, not just the helper. `MongoTtlIndex.ensure` behaving well is worth
   *  nothing if the serving app never calls it, and a flag at a call site is one a future
   *  wiring can drop without any test noticing. `UptimeMonitor` takes it from its
   *  `UptimeTier`, and `web.modules.webwiring.Wiring` passes `UptimeTier.Surfacing` — so constructing one
   *  the way that wiring does is the assertion. */
  it should "not rebuild the bucket index from a monitor wired the way the serving app wires it" in {
    val buckets = database.getCollection[Document]("uptimeBuckets")
    Await.ready(buckets.drop().toFuture(), SpecTimeouts.Io)
    Await.result(database.createCollection("uptimeBuckets").toFuture(), SpecTimeouts.Io)
    Await.result(buckets.createIndex(
      Indexes.ascending("bucket"),
      new com.mongodb.client.model.IndexOptions().expireAfter(100L, TimeUnit.SECONDS)
    ).toFuture(), SpecTimeouts.Io)
    forget()
    val pools   = _root_.tools.SpecThreadPools.tracking()
    val monitor = new UptimeMonitor(Some(database), tier = services.UptimeTier.Surfacing(), clock = _root_.tools.MongoTtlSpecClock.Pinned, sleep = _ => (), threadPools = pools)
    try {
      // The index work runs on a daemon thread, so give it room to have done the wrong thing.
      eventually(timeout(SpecTimeouts.Settle), interval(Span(150, Millis))) {
        sent("listIndexes") should be > 0
      }
      withClue("the serving app rebuilt an index it does not own: ")(sent("dropIndexes") shouldBe 0)
      expiryOf(buckets, "bucket") shouldBe Some(100L)
    } finally {
      // Leave nothing running on this client: the init goes on past the first `listIndexes` to
      // create uptimeServiceTags' index, and a `createIndexes` landing after the NEXT case's
      // `forget()` failed "ignore a compound index" (Main runs on b25f9a2ba and #3699). The init
      // runs on a VIRTUAL thread, which no `Thread.getAllStackTraces` lists: wait on its executor.
      withClue("the monitor's init was still running: ")(pools.virtualWorkEnded(SpecTimeouts.Settle) shouldBe true)
      monitor.close()
      Await.ready(buckets.drop().toFuture(), SpecTimeouts.Io)
    }
  }

  it should "ignore a compound index that merely mentions the field" in {
    val collection = sentinel("compound")
    Await.result(collection.createIndex(
      Indexes.compoundIndex(Indexes.ascending("service"), Indexes.ascending("at"))
    ).toFuture(), SpecTimeouts.Io)

    forget()
    MongoTtlIndex.reconcile(collection, "at", 86400L, "spec", mismatches)

    // A TTL index is single-field by definition; the compound one is not the index
    // being reconciled, so the single-field TTL still has to be CREATED.
    sent("createIndexes") shouldBe 1
    sent("collMod") shouldBe 0
    val ttlIndexes = Await.result(collection.listIndexes().toFuture(), SpecTimeouts.Io)
      .filter(_.get("expireAfterSeconds").isDefined)
    ttlIndexes.flatMap(_.get("key")).map(_.asDocument().keySet().asScala.toSet) shouldBe Seq(Set("at"))
  }

  /** THE COUNTER ITSELF, not `MongoTtlIndex`. `createIndexes`/`dropIndexes` have been
   *  retryable writes since MongoDB 4.4, and `itAll` runs every `it` suite against ONE
   *  shared mongod in parallel — a `WriteConflict` from some unrelated suite's concurrent
   *  DDL against the same storage-engine catalog can hit this spec's own `createIndex`
   *  call, and the driver retries it once, unprompted. That retry is a second wire
   *  message with the SAME `operationId` and a fresh `requestId` — reproduced directly here
   *  because provoking a real one needs contention this spec cannot reliably manufacture.
   *  A counter keyed by wire message (this spec's old behaviour) reads that as
   *  `MongoTtlIndex` sending two commands; keyed by `operationId`, it reads as one — which
   *  is what failed "ignore a compound index" under CI's contention and nowhere else. */
  it should "count a write the driver retried once as one command, not two" in {
    forget()
    val connectionDescription = new ConnectionDescription(new ServerId(new ClusterId(), new ServerAddress()))
    def attempt(requestId: Int) = new CommandStartedEvent(
      null, 42L, requestId, connectionDescription, database.name, "createIndexes", new org.bson.BsonDocument()
    )

    listener.commandStarted(attempt(requestId = 1))
    listener.commandStarted(attempt(requestId = 2))

    sent("createIndexes") shouldBe 1
  }
}
