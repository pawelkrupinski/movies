package controllers

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.atomic.AtomicBoolean
import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Clock, Instant}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*
import tools.{Eventually, MutableClock}

/**
 * The /debug snapshots: a country switch must be answered from memory, never wait
 * on the whole-collection re-read behind it, and never show a failed re-read as data.
 */
class RefreshingSnapshotSpec extends AnyFlatSpec with Matchers {

  private given ExecutionContext = tools.DedicatedThreads

  /** A read the spec can hold open, counting how often it ran and answering 1, 2, 3… */
  private final class GatedRead {
    val reads = new AtomicInteger(0)
    val gate = new AtomicReference[CountDownLatch](new CountDownLatch(0))
    val failNext = new AtomicBoolean(false)
    def apply(): Int = {
      gate.get.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      if failNext.get then { failNext.set(false); throw new IllegalStateException("mirror went away") }
      reads.incrementAndGet()
    }
  }

  private def eventually(cond: => Boolean): Unit = { Eventually.eventually(cond shouldBe true, pollMs = 5); () }
  /** What `get` answers while `read` is still held: at once, never after the read ([[tools.Answered]]). */
  private def answeredWhileHeld[A](read: GatedRead)(get: => A): A = {
    val got = tools.Answered.at("a get while the read hangs")(get)
    read.gate.get.getCount shouldBe 1
    got
  }

  private val Start = Instant.parse("2026-10-03T12:00:00Z")

  private def snapshotOf(read: GatedRead, clock: Clock, newest: Option[Instant] = None, store: SnapshotStore = SnapshotStore.none) =
    new RefreshingSnapshot[Int]("spec", () => read(), () => newest, refreshAfter = 15.seconds, clock, tools.SpecStopwatch.Frozen, store)

  /** What a previous app run left behind. */
  private class MapStore extends SnapshotStore {
    val saved = scala.collection.concurrent.TrieMap.empty[String, DebugSnapshot[?]]
    def load[A](key: String): Option[DebugSnapshot[A]] = saved.get(key).map(_.asInstanceOf[DebugSnapshot[A]])
    def save[A](key: String, snapshot: DebugSnapshot[A]): Unit = saved(key) = snapshot
  }

  "get" should "wait for the very first read" in {
    val read = new GatedRead
    snapshotOf(read, new MutableClock(Start)).get().value shouldBe 1
  }

  it should "answer from the current snapshot without re-reading while it is young" in {
    val read     = new GatedRead
    val snapshot = snapshotOf(read, new MutableClock(Start))
    snapshot.get()
    (1 to 5).foreach(_ => snapshot.get().value shouldBe 1)
    read.reads.get() shouldBe 1
  }

  it should "serve the old snapshot AT ONCE while a stale one's re-read is still running, then the new one" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val snapshot = snapshotOf(read, clock)
    snapshot.get()
    clock.advanceSeconds(16)
    read.gate.set(new CountDownLatch(1))   // the re-read hangs until released

    answeredWhileHeld(read)(snapshot.get()).value shouldBe 1

    read.gate.get.countDown()
    eventually(snapshot.get().value == 2)
  }

  it should "start only ONE re-read however many stale gets arrive while it runs" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val snapshot = snapshotOf(read, clock)
    snapshot.get()
    clock.advanceSeconds(16)
    read.gate.set(new CountDownLatch(1))
    (1 to 20).foreach(_ => snapshot.get())
    read.gate.get.countDown()
    eventually(snapshot.get().value == 2)
    read.reads.get() shouldBe 2
  }

  it should "keep the previous snapshot when a re-read fails" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val snapshot = snapshotOf(read, clock)
    snapshot.get()
    clock.advanceSeconds(16)
    read.failNext.set(true)
    snapshot.get().value shouldBe 1
    // The failed re-read has finished: the next stale get may try again, and still shows 1 until it lands.
    eventually(!read.failNext.get)
    snapshot.get().value shouldBe 1
    eventually(snapshot.get().value == 2)
  }

  it should "throw when the FIRST read fails, so the page shows an error, not an empty table" in {
    val read = new GatedRead
    read.failNext.set(true)
    an[IllegalStateException] should be thrownBy snapshotOf(read, new MutableClock(Start)).get()
  }

  it should "carry the mirror's newest stamp as of the read" in {
    val stamp = Start.minusSeconds(42)
    snapshotOf(new GatedRead, new MutableClock(Start), Some(stamp)).get().mirrorNewest shouldBe Some(stamp)
  }

  it should "serve what a previous run stored AT ONCE on its first get, and re-read it behind" in {
    val store = new MapStore
    store.saved("spec") = DebugSnapshot(41, None, Some(Start.minusSeconds(3600)))
    val read     = new GatedRead
    read.gate.set(new CountDownLatch(1))          // the fresh read hangs until released
    val snapshot = snapshotOf(read, new MutableClock(Start), store = store)

    answeredWhileHeld(read)(snapshot.get()).value shouldBe 41

    read.gate.get.countDown()
    eventually(snapshot.get().value == 1)
  }

  // Order independence #46 (shuffled, a loaded runner): a get judged the restored snapshot stale, the
  // re-read already running then published and cleared its marker, and only then did the get reach
  // refresh -- it started a SECOND read for the same staleness, whose 2 replaced the 1 the case waited
  // for. The clock the get's staleness check reads is where it is held, so that window is stepped exactly.
  it should "read the clock once per get, whether it serves, re-reads or waits" in {
    val read  = new GatedRead
    val clock = new MutableClock(Start)
    val snapshot = snapshotOf(read, clock)
    snapshot.get()
    clock.readCount shouldBe 1                 // the cold get: one read stamps the snapshot
    snapshot.get()
    clock.readCount shouldBe 2                 // a young one: one read to judge it
    clock.advanceSeconds(16)
    val before = clock.readCount
    snapshot.get()
    clock.readCount - before shouldBe 1        // a stale one: judged and its re-read stamped by that same read
  }

  it should "store every read, stamped with when it was taken" in {
    val store = new MapStore
    snapshotOf(new GatedRead, new MutableClock(Start), store = store).get()
    eventually(store.saved.contains("spec"))
    store.saved("spec") shouldBe DebugSnapshot(1, None, Some(Start))
  }

  // The read's in-flight marker was cleared by a callback queued AFTER its future completed, so a
  // stale ask landing between the two joined the finished read and started none. Stepped one task
  // at a time, the ask lands exactly there.
  it should "have finished a read before its future completes, so the next stale ask starts another" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val steps    = new tools.ManualScheduler(clock)
    val snapshot = new RefreshingSnapshot[Int]("spec", () => read(), () => None, refreshAfter = 15.seconds, clock, tools.SpecStopwatch.Frozen, store = SnapshotStore.none)(
      using ExecutionContext.fromExecutor(steps))
    snapshot.refreshIfOlderThan(60.seconds)
    steps.runUntil(read.reads.get() == 1)   // the read's own task has run; its callbacks have not
    clock.advanceSeconds(61)
    val second = snapshot.refreshIfOlderThan(60.seconds)
    steps.runUntil(second.isCompleted)
    steps.runDue()
    read.reads.get() shouldBe 2
  }

  // A read the executor refused never ran its body, so the marker its body clears stayed set: every
  // later ask joined that failed read and none was ever started again.
  it should "start a fresh read after one the executor refused" in {
    val read     = new GatedRead
    val refusals = new AtomicInteger(1)
    val refusing = new ExecutionContext {
      def execute(task: Runnable): Unit =
        if refusals.getAndDecrement() > 0 then throw new java.util.concurrent.RejectedExecutionException("busy") else task.run()
      def reportFailure(cause: Throwable): Unit = ()
    }
    val snapshot = new RefreshingSnapshot[Int]("spec", () => read(), () => None, refreshAfter = 15.seconds, new MutableClock(Start), tools.SpecStopwatch.Frozen, store = SnapshotStore.none)(
      using refusing)
    an[java.util.concurrent.RejectedExecutionException] should be thrownBy snapshot.get()
    snapshot.get().value shouldBe 1
  }

  // The in-flight marker clears before a read's save callback runs, so the next read can finish
  // and save first; the older save must not then overwrite it.
  it should "never store an older read over a newer one whose save ran first" in {
    val read  = new GatedRead
    val clock = new MutableClock(Start)
    val store = new MapStore
    val tasks = scala.collection.mutable.ArrayBuffer.empty[Runnable]
    def runAll(): Unit = while tasks.nonEmpty do { val t = tasks.remove(0); t.run() }
    val queued   = new ExecutionContext {
      def execute(task: Runnable): Unit = tasks += task
      def reportFailure(cause: Throwable): Unit = throw cause
    }
    val snapshot = new RefreshingSnapshot[Int]("spec", () => read(), () => None, refreshAfter = 15.seconds, clock, tools.SpecStopwatch.Frozen, store)(using queued)
    snapshot.refreshIfOlderThan(60.seconds)
    tasks.remove(0).run()                                    // the first read; its save callback now queued
    val firstSave = tasks.toSeq; tasks.clear()
    clock.advanceSeconds(61)
    snapshot.refreshIfOlderThan(60.seconds)
    runAll()                                                 // the second read, and its save
    firstSave.foreach(_.run())                               // the first read's save, last
    runAll()
    store.saved("spec").value shouldBe 2
  }

  "refreshIfOlderThan" should "re-read a snapshot past the threshold and leave a younger one alone" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val snapshot = snapshotOf(read, clock)
    scala.concurrent.Await.ready(snapshot.refreshIfOlderThan(60.seconds), SpecTimeouts.Io)   // nothing read yet: warms it, and says when
    read.reads.get() shouldBe 1
    clock.advanceSeconds(30)
    // Young: completes at once without a read — awaited, so "no read" is an answer, not a race lost.
    scala.concurrent.Await.ready(snapshot.refreshIfOlderThan(60.seconds), SpecTimeouts.Io)
    read.reads.get() shouldBe 1
    clock.advanceSeconds(31)
    snapshot.refreshIfOlderThan(60.seconds)
    eventually(read.reads.get() == 2)
  }

  "the store write" should "take turns on one writer: a later snapshot's save waits for an earlier one still writing, and lands after it" in {
    val read     = new GatedRead
    val clock    = new MutableClock(Start)
    val writing  = new java.util.concurrent.atomic.AtomicInteger(0)
    val overlap  = new java.util.concurrent.atomic.AtomicInteger(0)
    val firstIn  = new CountDownLatch(1)
    val release  = new CountDownLatch(1)
    val savedAt  = new java.util.concurrent.ConcurrentLinkedQueue[Int]
    val store = new SnapshotStore {
      def load[A](key: String): Option[DebugSnapshot[A]] = None
      def save[A](key: String, snapshot: DebugSnapshot[A]): Unit = {
        if writing.incrementAndGet() > 1 then overlap.incrementAndGet()
        firstIn.countDown()
        release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
        savedAt.add(snapshot.value.asInstanceOf[Int])
        writing.decrementAndGet(); ()
      }
    }
    val snapshot = snapshotOf(read, clock, store = store)
    val first = scala.concurrent.Future(snapshot.get())     // the first read; its save blocks in the store
    firstIn.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    clock.advanceSeconds(16)
    snapshot.get().value shouldBe 1                          // stale: starts the second read, answered from the first
    eventually(read.reads.get() == 2)
    release.countDown()
    eventually(savedAt.size == 2)
    overlap.get shouldBe 0
    scala.jdk.CollectionConverters.IterableHasAsScala(savedAt).asScala.toSeq shouldBe Seq(1, 2)
    first.value // keep the compiler honest about the unused future
  }
}
