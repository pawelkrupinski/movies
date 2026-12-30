package services.identity
package adapters

import java.util.concurrent.atomic.AtomicBoolean
import services.identitymodel.IdentityModelService
import services.lookupfill.StoredTmdbLookups
import services.tmdb.{AsyncIdentityHistory, HistoryEntry, HistoryTmdbDocuments, IdentityHistory, InMemoryIdentityHistory, InMemoryTmdbDocuments, TmdbKind, TmdbStore}
import models.{KinoMuza, Multikino, TmdbPersonId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ManualScheduler, MutableClock, TestWiring}

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.*
import services.identity.vocabulary.ObservationReads
import services.identity.measures.Listing
import ratchets.testsupport.ThePoint.thePoint
import tools.SpecCleanup.afterwards

/** The history never holds its callers ([[AsyncIdentityHistory]]): with its store blocked outright — Mongo stalled — the
 *  model's drains and the TMDB store's filings go on and finish all the same, a full queue drops and counts, and
 *  whatever was queued is written once the store answers. A blocking insert per write ran Germany's convergence
 *  tick past its 30-minute timeout (red #2301). */
class AsyncIdentityHistorySpec extends AnyFlatSpec with Matchers {
  /** A history store that writes nothing until `open` is counted down: every insert waits on it. `entered` counts down
   *  when the first insert has begun waiting. */
  private class Blocked extends IdentityHistory {
    val open    = new CountDownLatch(1)
    val entered = new CountDownLatch(1)
    val written = new InMemoryIdentityHistory
    def append(entries: Seq[HistoryEntry]): Unit = { entered.countDown(); open.await(); written.append(entries) }
  }
  private def entry(i: Int) = HistoryEntry(HistoryEntry.Failure, s"u$i", i.toLong, None, None, "b1", Some("http 429"))

  "an append" should "return at once with the store blocked, drop what overflows the queue, and count it" in {
    val store   = new Blocked
    val dropped = new AtomicLong
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, n => { dropped.addAndGet(n); () }, capacity = 10)
    // The writer holds one batch out of the queue while the store waits; how much of a burst that batch takes depends on
    // when its thread runs (one entry, or ten more taken mid-burst: 5 dropped on Main #2828's runner). So it is handed
    // exactly one first, and the burst follows only once the store holds it.
    history.append(Seq(entry(1)))
    store.entered.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    (2 to 25).foreach(i => history.append(Seq(entry(i))))
    // the queue's ten fill, and the other fourteen are dropped — never waited for
    dropped.get shouldBe 14L
    store.written.all shouldBe empty
    store.open.countDown()
    history.stopWithin(10.seconds)
    thePoint {
      store.written.all.map(_.id) shouldBe (1 to 11).map(i => s"u$i")
    }
  }

  /** A history whose writer is inside its first insert on `store`, which never answers. */
  private def historyStuckInAnInsert(store: Blocked): (AsyncIdentityHistory, Blocked) = {
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, _ => ())
    history.append(Seq(entry(1)))
    store.entered.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    (history, store)
  }

  "a stop" should "interrupt a writer still stuck in an insert once its budget runs out, not leave it behind" in {
    val interrupted = new CountDownLatch(1)
    val store = new Blocked {
      override def append(entries: Seq[HistoryEntry]): Unit =
        try super.append(entries) catch { case e: InterruptedException => interrupted.countDown(); throw e }
    }
    val (history, _) = historyStuckInAnInsert(store)
    history.stopWithin(1.milli)                                          // the store never answers: the budget runs out
    interrupted.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
  }

  // The ERROR lines of the next two cases are what infra's WorkerErrorLogRate counts: a history write lost is a page.
  "a write that throws" should "log the entries it could not write at ERROR, and the writer goes on" in {
    val failing = new IdentityHistory { def append(entries: Seq[HistoryEntry]): Unit = throw new IllegalStateException("mongo down") }
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, failing, _ => ())
    val lines   = _root_.tools.LogCapture.errors(classOf[AsyncIdentityHistory].getName) {
      history.append(Seq(entry(1))); history.stopWithin(10.seconds)
    }
    thePoint {
      lines shouldBe Seq("identity history: 1 entr(ies) not written: java.lang.IllegalStateException: mongo down")
    }
  }

  "a stop that interrupts a writer with entries still queued" should "log it at ERROR, naming what was lost" in {
    val (history, _) = historyStuckInAnInsert(new Blocked)
    history.append(Seq(entry(2)))                                        // queued behind the stuck insert
    val lines = _root_.tools.LogCapture.errors(classOf[AsyncIdentityHistory].getName)(history.stopWithin(1.milli))
    thePoint {
      lines shouldBe Seq("identity history: the writer did not finish within 1 millisecond (1 entr(ies) queued) -- interrupted")
    }
  }

  "a backlog of one listing's changes" should "hold only its latest, from what the first one replaced, and drop none" in {
    // A re-resolve after a model bump with Mongo down moves one listing several times: every intermediate change took a
    // slot of the queue, and the queue's overflow dropped the newest -- the listings' latest values, the ones that matter.
    val store   = new Blocked
    val dropped = new AtomicLong
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, n => { dropped.addAndGet(n); () }, capacity = 10)
    def doc(v: Int) = new org.bson.BsonDocument("v", new org.bson.BsonInt32(v))
    def change(listing: Int, step: Int) =
      HistoryEntry(HistoryEntry.Listing, s"L$listing", 100L * step + listing, Some(doc(step)), Some(doc(step + 1)), "b1")
    history.append(Seq(change(0, 0)))   // the writer holds this one while the store waits
    store.entered.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    for step <- 1 to 30; listing <- 1 to 5 do history.append(Seq(change(listing, step)))   // 150 entries, 5 listings
    history.queued shouldBe 5
    dropped.get shouldBe 0L
    store.open.countDown()
    history.stopWithin(10.seconds)
    thePoint {
      (1 to 5).foreach { listing =>
        val written = store.written.of(HistoryEntry.Listing, Seq(s"L$listing"))
        written.map(e => (e.at, e.before, e.after)) shouldBe Seq((3000L + listing, Some(doc(1)), Some(doc(31))))
      }
    }
  }

  "a backlog of one listing's takes" should "keep every one of them: each take change is a moment its flips are read from" in {
    val writerOpen = new CountDownLatch(1)
    val store   = new CallerInserts(writerOpen)
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, _ => ())
    store.down.set(true)
    (1 to 4).foreach(i => history.append(Seq(takeEntry(1).copy(at = 1000L + i))))   // the first fails, the rest queue
    writerOpen.countDown()
    history.stopWithin(10.seconds)
    store.written.of(HistoryEntry.Take, Seq("N|Kino|page|Film 1")).map(_.at) shouldBe (1001L to 1004L)
  }

  "a take change" should "be in the store when append returns, so a worker killed with a backlog queued loses no take" in {
    // The store stalls the writer's backlog (a batch of listing moves, Mongo slow), then the worker dies — an OOM or a
    // SIGKILL, no shutdown hook, so no stop() writes the queue out. A take queued behind that backlog would be lost, and
    // identity_history would have a gap exactly around the restart (flip-timeline, the replays and TakeReversals' boot
    // seed read it); a take written with the projection's own write is not.
    val durable = new InMemoryIdentityHistory
    val stalled = new CountDownLatch(1)
    val store   = new IdentityHistory {
      def append(entries: Seq[HistoryEntry]): Unit =
        if entries.exists(_.kind == HistoryEntry.Listing) then stalled.await() else durable.append(entries)
    }
    def take(i: Int) = HistoryEntry(HistoryEntry.Take, s"N|Kino|page|Film $i", 1000L + i, None,
      Some(new org.bson.BsonDocument("tmdb_after", new org.bson.BsonString(s"$i"))), "b1")
    val dying = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, _ => ())
    dying.append((1 to 3).map(i => HistoryEntry(HistoryEntry.Listing, s"N|Kino|page|Film $i", i.toLong, None, None, "b1")))
    dying.append((1 to 150).map(take))   // more than one small batch
    // killed here: `dying` is abandoned, never stopped; a fresh worker reads the same store at boot
    afterwards(stalled.countDown()) {
      durable.since(Seq(HistoryEntry.Take), 0L).map(_.id) shouldBe (1 to 150).map(i => s"N|Kino|page|Film $i")
    }
  }

  /** A store counting the inserts made on a caller's thread (not the history's writer), failing those while `down`; the
   *  writer's wait on `writerOpen`. */
  private final class CallerInserts(writerOpen: CountDownLatch = new CountDownLatch(0)) extends IdentityHistory {
    val written  = new InMemoryIdentityHistory
    val onCaller = new AtomicLong
    val down = new AtomicBoolean(false)
    def append(entries: Seq[HistoryEntry]): Unit =
      if Thread.currentThread.getName == "identity-history-writer" then { writerOpen.await(); written.append(entries) }
      else { onCaller.incrementAndGet(); if down.get then throw new RuntimeException("mongo down") else written.append(entries) }
  }
  private def takeEntry(i: Int) = HistoryEntry(HistoryEntry.Take, s"N|Kino|page|Film $i", 1000L + i, None, None, "b1")

  "a projection moving many takes" should "write at most a bounded number of them on its own thread, queueing the rest" in {
    // a deploy's projection moving tens of thousands of takes did hundreds of ~2.4 MB inserts on the projection's thread
    val store   = new CallerInserts
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, _ => ())
    history.append((1 to 20000).map(takeEntry))
    store.onCaller.get shouldBe (AsyncIdentityHistory.DurableLimit / AsyncIdentityHistory.DurableBatch).toLong
    history.stopWithin(10.seconds)
    thePoint {
      store.written.since(Seq(HistoryEntry.Take), 0L).size shouldBe 20000
    }
  }

  "a take insert that fails" should "send the projection's takes to the queue until the writer reaches the store again" in {
    // Mongo down: every 100-take batch waited out the driver's timeout on the projection's thread, append after append
    val writerOpen = new CountDownLatch(1)
    val store   = new CallerInserts(writerOpen)
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, _ => ())
    store.down.set(true)
    history.append((1 to 300).map(takeEntry))
    history.append((301 to 400).map(takeEntry))
    store.onCaller.get shouldBe 1L                                   // one attempt, then queued
    store.down.set(false)
    writerOpen.countDown()
    val deadline = System.nanoTime() + tools.SpecTimeouts.Io.toNanos
    while !history.takesOnCaller && System.nanoTime() < deadline do Thread.onSpinWait()
    history.takesOnCaller shouldBe true
    history.append((401 to 450).map(takeEntry))                      // the writer wrote: the takes are the caller's again
    store.onCaller.get shouldBe 2L
    history.stopWithin(10.seconds)
    thePoint {
      store.written.since(Seq(HistoryEntry.Take), 0L).size shouldBe 450
    }
  }

  "the model's drains and the TMDB store's filings" should "finish with the history's store blocked outright" in {
    val clock   = new MutableClock(TestWiring.FixedInstant)
    val store   = new Blocked
    val dropped = new AtomicLong
    val history = new AsyncIdentityHistory(_root_.tools.ThreadPools.Unmanaged, store, n => { dropped.addAndGet(n); () })
    val docs    = new HistoryTmdbDocuments(new InMemoryTmdbDocuments, history, clock, "b1")
    val tmdb    = new TmdbStore(docs, clock, history = history, build = "b1", feed = new services.tmdb.FiledAnswerFeed)
    val titles  = services.movies.SingleCountryNormalizer.titleNormalizer
    val reads   = new ObservationReads
    import OneShowing.of as row
    val service = new IdentityModelService(
      () => new IncrementalResolver(new StoredTmdbLookups(tmdb, "pl-PL", UnansweredTmdbLookups, reads), titles, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore),
      reads, () => Listing.distinct(Listing.all(Seq(Multikino -> Seq(row(Multikino, "Lalka"))), titles)), titles, 1.second,
      // The spec drains on its own thread, so nothing else may: the model is single-threaded. With a real scheduler, every
      // minute the clock moved put the event's settle deadline in the past, its drain ran at once on the scheduler's
      // thread beside the spec's, and one drain's release of its prefetched documents broke the other's (Main #2701).
      new ManualScheduler(clock), clock = clock, history = history, build = "b1")
    service.takeUp()
    (1 to 50).foreach { i =>
      tmdb.people(s"q$i", Seq(TmdbPersonId(i)))
      service.venueScraped(KinoMuza.displayName, ModelRead.corpus(Seq(KinoMuza -> (1 to i).map(n => row(KinoMuza, s"Film $n"))), titles))
      clock.advance(java.time.Duration.ofMinutes(1))
      service.drain()
    }
    store.written.all shouldBe empty   // nothing written yet: the store never answered, and nothing waited on it
    store.open.countDown()
    history.stopWithin(10.seconds)
    thePoint {
      (store.written.all.size.toLong + dropped.get) should be > 50L
      store.written.all.map(_.kind).toSet should contain allOf (HistoryEntry.Listing, HistoryEntry.answer(TmdbKind.Query))
    }
  }
}
