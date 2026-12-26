package services.identitymodel

import java.time.Instant
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.concurrent.duration.*

import ch.qos.logback.classic.Level
import models.{CinemaMovie, Helios, Movie}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{IdentityCalibration, IncrementalResolver, InMemoryIdentityModelStore, NoFilmLookups}
import services.identity.measures.Listing
import services.identity.vocabulary.ObservationReads
import services.movies.SingleCountryNormalizer
import services.tmdb.{HistoryEntry, IdentityHistory}
import tools.{LogCapture, ManualScheduler, MutableClock, SpecPool}
import tools.ThePoint.thePoint

/** What the model's thread says and schedules when a take-up, a drain or a reader's request fails: the log lines at their
 *  levels, the one deadline a failure leaves, and what a cancelled request leaves running. */
class IdentityModelServiceLogSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val serviceLog = classOf[IdentityModelService].getName
  private val start      = Instant.parse("2026-12-26T10:00:00Z")
  private val settle     = 10.seconds

  private def engine(): IncrementalResolver =
    new IncrementalResolver(NoFilmLookups, normalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
  private def listing(n: Int): Listing =
    Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None, Some(s"https://example.org/helios/$n"), None, Nil, Nil, Nil), normalizer)
  private def scraped(service: IdentityModelService): Unit = service.venueScraped("Helios", Seq(listing(1)))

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

  private def lines(events: Seq[ch.qos.logback.classic.spi.ILoggingEvent]) = events.map(e => e.getLevel -> e.getFormattedMessage)

  "a take-up that fails" should "log the failure at ERROR, say the model is down, and leave one retry a minute on" in {
    val world  = new Manual(() => throw new IllegalStateException("store unreachable"))
    val events = LogCapture.thisThread(serviceLog) { world.service.start(); world.manual.runDue() }
    thePoint {
      lines(events) shouldBe Seq(Level.ERROR -> "identity model: take-up failed: java.lang.IllegalStateException: store unreachable",
        Level.WARN -> "identity model: down — take-up retried in 60s")
      world.manual.pendingDueMillis shouldBe Seq(start.toEpochMilli + 60000L)
    }
  }

  "a take-up that succeeds" should "say how many listings and families it holds, what it took and what its lookups read" in {
    val taken  = engine()
    val world  = new Manual(() => taken, reading = () => "lookups read")
    val events = LogCapture.thisThread(serviceLog) { world.service.takeUp() }
    lines(events) shouldBe Seq(Level.INFO ->
      s"identity model: taken up — 0 listings in 0 families, 0 re-resolved (${taken.timings.render}; lookups read); ${taken.sizes.render}")
  }

  "a take-up whose announcement fails" should "be logged at ERROR, and rebuild the model" in {
    val announced = new AtomicInteger()
    val metrics   = new Told
    val world     = new Manual(() => engine(), metrics = metrics, takenUp = () => if (announced.incrementAndGet() == 1) throw new IllegalStateException("projection down"))
    val events    = LogCapture.thisThread(serviceLog) { world.service.takeUp() }
    thePoint {
      lines(events).filter(_._1 == Level.ERROR) shouldBe
        Seq(Level.ERROR -> "identity model: announce the take-up failed — rebuilding from its store: java.lang.IllegalStateException: projection down")
      (announced.get, metrics.rebuilds.get) shouldBe (2, 1)
    }
  }

  "a drain that fails on a tick" should "rebuild the model from its store, logging why at ERROR" in {
    val metrics = new Told
    val world   = new Manual(() => engine(), metrics = metrics, batched = _ => throw new IllegalStateException("batch told badly"))
    world.service.takeUp()
    scraped(world.service)
    val events = LogCapture.thisThread(serviceLog) { world.service.tick() }
    thePoint {
      lines(events).filter(_._1 == Level.ERROR) shouldBe
        Seq(Level.ERROR -> "identity model: drain failed — rebuilding from its store: java.lang.IllegalStateException: batch told badly")
      metrics.rebuilds.get shouldBe 1
    }
  }

  "a catch-up that fails, and a rebuild that fails too" should "each be logged at ERROR by what failed" in {
    val built     = new AtomicInteger()
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val service   = new IdentityModelService(() => if (built.incrementAndGet() == 1) engine() else throw new IllegalStateException("store gone"),
      new ObservationReads, () => Nil, normalizer, 1.hour, scheduler, clock = new MutableClock(start),
      batched = _ => throw new IllegalStateException("batch told badly"))
    SpecPool.shuttingDown(scheduler) {
      service.current(10.seconds) shouldBe defined
      scraped(service)
      val events = LogCapture.capture(serviceLog) { service.peek(10.seconds) }
      thePoint {
        lines(events).filter(_._1 == Level.ERROR) shouldBe Seq(
          Level.ERROR -> "identity model: catch up failed — rebuilding from its store: java.lang.IllegalStateException: batch told badly",
          Level.ERROR -> "identity model: rebuild failed: java.lang.IllegalStateException: store gone")
      }
    }
  }

  "a page settle that fails" should "be warned of, and tried again one settle on" in {
    val world = new Manual(() => engine(), beforeDrain = () => throw new IllegalStateException("pages timed out"))
    world.service.takeUp()
    scraped(world.service)
    val events = LogCapture.thisThread(serviceLog) { world.manual.advance(java.time.Duration.ofSeconds(2)) }
    thePoint {
      lines(events) shouldBe Seq(Level.WARN ->
        "identity model: settling announced pages failed — retried at the next drain: java.lang.IllegalStateException: pages timed out")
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
      service.caughtUp(100.millis)(_ => try release.await(5, TimeUnit.SECONDS) catch { case _: InterruptedException => interrupted.set(true); false }) shouldBe None
      release.countDown()
      scheduler.submit((() => ()): Runnable).get(5, TimeUnit.SECONDS)
      thePoint { interrupted.get shouldBe false }
    }
  }

  "a reader's request that fails" should "be logged at ERROR with its cause, and answer none" in {
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val service   = new IdentityModelService(() => engine(), new ObservationReads, () => Nil, normalizer, 1.hour, scheduler, clock = new MutableClock(start))
    SpecPool.shuttingDown(scheduler) {
      service.takeUp()
      var answered: Option[Int] = Some(0)
      val events = LogCapture.capture(serviceLog) { answered = service.caughtUp(10.seconds)(_ => throw new IllegalStateException("read failed")) }
      thePoint {
        answered shouldBe None
        lines(events).filter(_._1 == Level.ERROR) shouldBe
          Seq(Level.ERROR -> "identity model: a reader's request failed: java.lang.IllegalStateException: read failed")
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

  "a take-up with no reading to report" should "log an empty one" in {
    val taken   = engine()
    val clock   = new MutableClock(start)
    val service = new IdentityModelService(() => taken, new ObservationReads, () => Nil, normalizer, settle, new ManualScheduler(clock), clock = clock)
    val events  = LogCapture.thisThread(serviceLog) { service.takeUp() }
    lines(events) shouldBe Seq(Level.INFO ->
      s"identity model: taken up — 0 listings in 0 families, 0 re-resolved (${taken.timings.render}; ); ${taken.sizes.render}")
  }

  "the silent metrics" should "take every report of the gate and the retention without a word" in {
    val silent = IdentityModelMetrics.Silent
    silent.held(1, 2.0); silent.promoted(Seq(1.0), IdentityModelMetrics.Phase.Boot); silent.bounded(Seq(1.0))
    silent.retention(1, 2, 3); silent.twinsDeleted(1, IdentityModelMetrics.Phase.Drain)
    IdentityModelMetrics.Phase.values.map(_.label) shouldBe Array("boot", "drain")
  }
}
