package services.tmdb

import scala.concurrent.duration.*

import play.api.Logging

/**
 * `inner`, written on a thread of its own: [[append]] only offers the entries to a bounded queue and returns — the
 * model's drain and the TMDB store's writes never wait on the history's Mongo. The writer takes
 * up to [[AsyncIdentityHistory.Batch]] at a time. A queue full (Mongo slow or down) DROPS the entries, counted by
 * `dropped`, rather than holding the caller: the history explains the system, it never slows it — a blocking insert per
 * write made Germany's convergence tick run past its 30-minute timeout (red #2301, 379dec67b). [[stop]] writes what is
 * queued, within its budget.
 *
 * Except the TAKE entries ([[AsyncIdentityHistory.Durable]]): those are written on the caller's thread, in batches of
 * [[AsyncIdentityHistory.DurableBatch]], before [[append]] returns — right after the projection's own film write. A
 * worker killed by an OOM or a SIGKILL runs no stop(), so whatever the queue held is lost, and a take lost there leaves
 * identity_history a gap exactly around the restart (flip-timeline, the replays, [[TakeReversals]]' boot seed). The
 * cost: one insert per projection that moved a take (p50 1 take, p99 34-149, a few ms; 2026-11-06). Bounded: at most
 * [[AsyncIdentityHistory.DurableLimit]] takes an append are written so (a deploy's projection moving tens of thousands
 * would otherwise insert hundreds of times on the projection's thread), the rest queued; and once a take insert throws,
 * every take is queued -- the failed batch and the rest -- until the writer reaches the store again, so a Mongo that is
 * down costs the projection one timeout, not one per batch and per projection.
 *
 * The queue holds one entry per value: a change of an answer, a venue page or a listing (`listing`, `answer:*`) queued
 * while an earlier change of the same document still waits is COALESCED into it ([[AsyncIdentityHistory.coalesced]]),
 * which keeps the earlier one's place and `before` and takes the later one's `after`, `at` and build -- so a re-resolve
 * after a model bump, Mongo slow or down, holds each document's latest value in one slot instead of every intermediate
 * one, and the overflow that dropped the newest values (the ones that matter) needs that many more documents. The value
 * chain stays whole: each document's entries still read, oldest first, from what it was to what it is
 * ([[IdentityHistory.valueAt]], [[RetainedListings.fromHistory]]); only the values it held in between, while the store
 * was out of reach, are not kept. The EVENTS ([[AsyncIdentityHistory.Events]]: take changes and failures) are never
 * coalesced: each take change is a moment `scripts/flip-timeline` and [[TakeHistory.reversalsHeld]] read a flip from (a
 * listing moved away and back is two entries that coalesced would be none), each failure a moment
 * [[TakeExplanation]] places. What still overflows is dropped and counted.
 */
final class AsyncIdentityHistory(threadPools: tools.ThreadPools, inner: IdentityHistory, dropped: Long => Unit, capacity: Int = AsyncIdentityHistory.Capacity)
    extends IdentityHistory with tools.Stoppable with Logging {
  private val queue   = new AsyncIdentityHistory.Backlog(capacity)
  private val running = new java.util.concurrent.atomic.AtomicBoolean(true)
  // Set when a stop's budget ran out: the writer gives up what is queued rather than keep at it after the stop.
  private val abandoned = new java.util.concurrent.atomic.AtomicBoolean(false)
  // Declared before the writer starts: it reads every flag from its first pass.
  /** Whether take entries are written on the caller's thread: false from a take insert that threw until the writer's
   *  next insert lands. */
  private val reachable = new java.util.concurrent.atomic.AtomicBoolean(true)
  private val writerPool = threadPools.singleThreadExecutor("identity-history-writer", queueCapacity = 1)
  private val writer     = writerPool.submit[Unit](() => writeUntilStopped())

  private[services] def takesOnCaller: Boolean = reachable.get

  def append(entries: Seq[HistoryEntry]): Unit = {
    val (takes, others) = entries.partition(e => AsyncIdentityHistory.Durable(e.kind))
    val (durable, over) = takes.splitAt(AsyncIdentityHistory.DurableLimit)
    val unwritten = durable.grouped(AsyncIdentityHistory.DurableBatch).flatMap { batch =>
      if (!reachable.get) batch
      else
        try { inner.append(batch); Nil }
        catch { case scala.util.control.NonFatal(e) =>
          reachable.set(false)
          logger.warn(s"identity history: a take insert failed -- takes queued until the store is reached again: $e"); batch
        }
    }.toSeq
    var lost = 0L
    (unwritten ++ over ++ others).foreach(e => if (!queue.offer(e)) lost += 1)
    if (lost > 0) dropped(lost)
  }

  /** The writer's loop: until stopped with nothing queued, or abandoned past a stop's budget. */
  private def writeUntilStopped(): Unit =
    try while (!abandoned.get && (running.get || !queue.isEmpty)) writeSome()
    catch { case _: InterruptedException => () }                         // stopped past its budget

  private def writeSome(): Unit = {
    val batch = queue.take(AsyncIdentityHistory.Batch, 200L)
    if (batch.nonEmpty)
      try { inner.append(batch); reachable.set(true) }
      catch { case scala.util.control.NonFatal(e) => logger.error(s"identity history: ${batch.size} entr(ies) not written: $e") }
  }

  /** How many entries wait to be written. */
  def queued: Int = queue.size

  def stop(): Unit = stopWithin(AsyncIdentityHistory.StopBudget)
  /** Writes what is queued within `budget`; a writer still at it then (an insert hung on a Mongo out of reach) is
   *  interrupted, so it does not outlive the stop. */
  override def stopWithin(budget: FiniteDuration): Unit = {
    running.set(false)
    try writer.get(budget.toMillis.max(1L), java.util.concurrent.TimeUnit.MILLISECONDS)
    catch { case _: java.util.concurrent.TimeoutException =>
      val queued = queue.size
      val line   = s"identity history: the writer did not finish within $budget ($queued entr(ies) queued) -- interrupted"
      if (queued == 0) logger.info(line) else logger.error(line) // nothing queued: nothing lost
      abandoned.set(true)
      writer.cancel(true)
    }
    val _ = writerPool.shutdownNow()
  }
}

object AsyncIdentityHistory {
  /** Entries held at most while the writer catches up: a take-up's worth of listing moves, a few MB. A document's
   *  coalesced changes take one. */
  val Capacity = 50000
  /** Entries one insert writes at most. */
  val Batch = 1000
  val StopBudget: FiniteDuration = 10.seconds
  /** The kinds written before [[AsyncIdentityHistory.append]] returns: the takes, which a restart must not lose. */
  val Durable: Set[String] = Set(HistoryEntry.Take)
  /** Take entries one synchronous insert writes at most (a German take entry is ~24 kB: ~2.4 MB an insert). */
  val DurableBatch = 100
  /** Take entries one append writes on the caller's thread at most: ten inserts, past the prod p99 of 34-149 takes a
   *  projection (2026-11-06) many times over; a deploy's projection moving more queues the rest. */
  val DurableLimit = 1000

  /** The kinds whose every entry is kept as written, never coalesced: moments, not values ([[AsyncIdentityHistory]]). */
  val Events: Set[String] = Set(HistoryEntry.Take, HistoryEntry.Failure)

  /** `earlier` and `later`, changes of one document queued in that order, as one: from what `earlier` replaced to what
   *  `later` left, at `later`'s moment. */
  def coalesced(earlier: HistoryEntry, later: HistoryEntry): HistoryEntry =
    later.copy(before = earlier.before, beforeUnknown = earlier.beforeUnknown)

  /** The writer's queue: at most `capacity` entries, oldest first, one per document of a value kind (a later change
   *  [[coalesced]] into the one waiting, in its place) and each event in a slot of its own. [[offer]] never waits.
   *  Lock-free: each waiting entry sits in its slot (`held`), the slots in the order their first entry came (`order`),
   *  and a slot is put in that order only by the offer that filled it, after filling it; the writer takes a slot's
   *  entry out with the slot, so a change coalesced meanwhile goes with it or, arriving after, opens the slot again. */
  private[services] final class Backlog(capacity: Int) {
    private val held   = new java.util.concurrent.ConcurrentHashMap[AnyRef, HistoryEntry]()
    private val order  = new java.util.concurrent.LinkedBlockingQueue[AnyRef]()
    private val count  = new java.util.concurrent.atomic.AtomicInteger(0)
    private val serial = new java.util.concurrent.atomic.AtomicLong(0L)

    /** Whether `entry` is held: false when the queue is full and nothing waiting is of its document. */
    def offer(entry: HistoryEntry): Boolean = {
      val slot: AnyRef = if (Events(entry.kind)) java.lang.Long.valueOf(serial.incrementAndGet()) else (entry.kind, entry.id)
      var opened = false
      val kept = held.compute(slot, (_, waiting) => Option(waiting) match {
        case Some(waited) => coalesced(waited, entry)                       // keeps its place in `order`
        case None if count.incrementAndGet() <= capacity => opened = true; entry
        case None => count.decrementAndGet(); null                          // compute's contract: null holds nothing
      })
      if (opened) { val _ = order.add(slot) }
      Option(kept).isDefined
    }

    /** Up to `max` entries, oldest first, taken out; waits up to `waitMillis` for the first. */
    def take(max: Int, waitMillis: Long): Seq[HistoryEntry] = {
      Option(order.poll(waitMillis, java.util.concurrent.TimeUnit.MILLISECONDS)) match {
      case None => Nil
      case Some(first) =>
        val slots = new java.util.ArrayList[AnyRef]()
        slots.add(first)
        order.drainTo(slots, max - 1)
        val out = Seq.newBuilder[HistoryEntry]
        slots.forEach { slot =>
          Option(held.remove(slot)).foreach { entry => count.decrementAndGet(); out += entry }
        }
        out.result()
      }
    }

    def size: Int        = count.get()
    def isEmpty: Boolean = count.get() == 0
  }
}
