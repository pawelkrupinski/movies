package services.identitymodel

import java.time.Instant
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{IdentityCalibration, IncrementalResolver, InMemoryIdentityModelStore, NoFilmLookups}
import services.identity.vocabulary.ObservationReads
import services.tmdb.{HistoryEntry, IdentityHistory}
import tools.{ManualScheduler, MutableClock, SpecPool, SpecTimeouts}
import ratchets.testsupport.ThePoint.thePoint

/** What the model's thread schedules and does when a take-up, a drain or a reader's request fails: the one deadline a
 *  failure leaves, the rebuilds, and what a cancelled request leaves running. */
class IdentityModelServiceLogSpec extends AnyFlatSpec with Matchers {
  private val normalizer = ListingFixtures.normalizer
  private val start      = Instant.parse("2026-12-26T10:00:00Z")
  private val settle     = 10.seconds

  private def engine(): IncrementalResolver =
    new IncrementalResolver(NoFilmLookups, normalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
  private def scraped(service: IdentityModelService): Unit = service.venueScraped("Helios", Seq(ListingFixtures.listing(1)))

  private final class Told extends IdentityModelMetrics {
    val rebuilds = new AtomicInteger()
    def batch(batch: ModelBatch): Unit = (); def takeUpFailed(): Unit = ()
    def rebuilt(): Unit = { rebuilds.incrementAndGet(); () }
  }

  private final class Manual(newModel: () => IncrementalResolver, metrics: IdentityModelMetrics = IdentityModelMetrics.Silent,
                             batched: ModelBatch => Unit = _ => (), beforeDrain: () => Unit = () => (), reading: () => String = () => "",
                             takenUp: () => Unit = () => (), history: IdentityHistory = IdentityHistory.Discard) {
    val clock   = new MutableClock(start)
    val manual  = new ManualScheduler(clock)
    val service = new IdentityModelService(newModel, new ObservationReads, () => Nil, normalizer, settle, manual, metrics = metrics,
      batched = batched, reading = reading, beforeDrain = beforeDrain, takenUp = takenUp, clock = clock, history = history)
  }

  "a take-up that fails" should "leave one retry a minute on" in {
    val world  = new Manual(() => throw new IllegalStateException("store unreachable"))
    // WorkerErrorLogRate counts this line: while the take-up fails the model serves nothing and retries every minute.
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[IdentityModelService].getName){ world.service.start(); world.manual.runDue() }
    thePoint {
      world.manual.pendingDueMillis shouldBe Seq(start.toEpochMilli + 60000L)
      lines shouldBe Seq("identity model: take-up failed: java.lang.IllegalStateException: store unreachable")
    }
  }

  "a take-up whose announcement fails" should "rebuild the model" in {
    val announced = new AtomicInteger()
    val metrics   = new Told
    val world     = new Manual(() => engine(), metrics = metrics, takenUp = () => if announced.incrementAndGet() == 1 then throw new IllegalStateException("projection down"))
    world.service.takeUp()
    thePoint {
      (announced.get, metrics.rebuilds.get) shouldBe (2, 1)
    }
  }

  "a drain that fails on a tick" should "rebuild the model from its store" in {
    val metrics = new Told
    val world   = new Manual(() => engine(), metrics = metrics, batched = _ => throw new IllegalStateException("batch told badly"))
    world.service.takeUp()
    scraped(world.service)
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[IdentityModelService].getName)(world.service.tick())
    thePoint {
      metrics.rebuilds.get shouldBe 1
      lines shouldBe Seq("identity model: drain failed — rebuilding from its store: java.lang.IllegalStateException: batch told badly")
    }
  }

  "a page settle that fails" should "be tried again one settle on" in {
    val world = new Manual(() => engine(), beforeDrain = () => throw new IllegalStateException("pages timed out"))
    world.service.takeUp()
    scraped(world.service)
    world.manual.advance(java.time.Duration.ofSeconds(2))
    thePoint {
      world.manual.pendingDueMillis shouldBe Seq(start.toEpochMilli + 2000L + settle.toMillis)
    }
  }

  "a second event while a drain is due" should "replace it without interrupting anything" in {
    val world = new Manual(() => engine())
    world.service.takeUp()
    world.service.wake(); world.service.wake()
    thePoint {
      world.manual.pendingDueMillis.size shouldBe 1
      world.manual.interruptingCancels shouldBe 0
    }
  }

  "a tick before any take-up" should "take up nothing" in {
    val built = new AtomicInteger()
    val world = new Manual(() => { built.incrementAndGet(); engine() })
    world.service.tick()
    built.get shouldBe 0
  }

  "a reader's request that ran out of time" should "be cancelled without interrupting the thread running it" in {
    val scheduler   = Executors.newSingleThreadScheduledExecutor()
    val service     = new IdentityModelService(() => engine(), new ObservationReads, () => Nil, normalizer, 1.hour, scheduler, clock = new MutableClock(start))
    val release     = new CountDownLatch(1)
    val interrupted = new AtomicBoolean(false)
    SpecPool.shuttingDown(scheduler) {
      service.takeUp()
      service.caughtUp(100.millis)(_ => try release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) catch { case _: InterruptedException => interrupted.set(true); false }) shouldBe None
      release.countDown()
      scheduler.submit((() => ()): Runnable).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      thePoint { interrupted.get shouldBe false }
    }
  }

  "a reader's request that fails" should "answer none" in {
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val service   = new IdentityModelService(() => engine(), new ObservationReads, () => Nil, normalizer, 1.hour, scheduler, clock = new MutableClock(start))
    SpecPool.shuttingDown(scheduler) {
      service.takeUp()
      var answered: Option[Boolean] = Some(true)
      val lines = _root_.tools.LogCapture.errorsThisThread(classOf[IdentityModelService].getName){ answered = service.caughtUp(10.seconds)(_ => throw new IllegalStateException("read failed")) }
      thePoint {
        answered shouldBe None
        lines shouldBe Seq("identity model: a reader's request failed: java.lang.IllegalStateException: read failed")
      }
    }
  }

  "a drain that moved listings" should "append them to the history it is given" in {
    val kept    = new java.util.concurrent.ConcurrentLinkedQueue[HistoryEntry]()
    val history = new IdentityHistory { def append(entries: Seq[HistoryEntry]): Unit = entries.foreach(e => { kept.add(e); () }) }
    val world   = new Manual(() => engine(), history = history)
    world.service.takeUp()
    scraped(world.service)
    world.service.drain()
    kept.isEmpty shouldBe false
  }

  "a drained batch" should "say it moved something when a venue or a family did" in {
    def batch(venues: Int, resolved: Int) = ModelBatch(venues, 0, resolved, 0, 0.0, IncrementalResolver.FamilySizes(Nil, 0, 0, 0))
    (batch(0, 0).moved, batch(1, 0).moved, batch(0, 1).moved) shouldBe (false, true, true)
  }

  "a deadline that is no sooner than the drain an event already woke" should "leave that drain due, never replace it" in {
    lazy val world: Manual = new Manual(() => engine(), beforeDrain = () => { world.service.wake(); throw new IllegalStateException("pages timed out") })
    world.service.takeUp()
    scraped(world.service)
    world.manual.advance(java.time.Duration.ofSeconds(2))
    thePoint {
      world.manual.pendingDueMillis shouldBe Seq(start.toEpochMilli + 4000L)
    }
  }

  "the silent metrics" should "take every report of the gate and the retention without a word" in {
    val silent = IdentityModelMetrics.Silent
    silent.held(1, 2.0); silent.promoted(Seq(1.0), IdentityModelMetrics.Phase.Boot); silent.bounded(Seq(1.0))
    silent.retention(1, 2, 3); silent.twinsDeleted(1, IdentityModelMetrics.Phase.Drain)
    IdentityModelMetrics.Phase.values.map(_.label) shouldBe Array("boot", "drain")
  }
}
