package services.movies

import java.util.Locale
import java.util.concurrent.atomic.AtomicReference

import org.bson.BsonDocument
import play.api.Logging

/**
 * Keeps ONE change-stream's resume token in its [[ResumeTokenStore]] (`change_stream_tokens`,
 * `_id = streamId`, in the worker) so the cursor reopens — after a terminal error, and the big win, after
 * a WORKER RESTART — from where it left off, REPLAYING events that landed while the
 * process was down. That closes the downtime gap the consumers' periodic backstops
 * (cache rehydrate / sweeper reconcile) exist for.
 *
 * One instance per watched collection: `MongoMovieChangeFeed` owns the `"movies"`
 * token, `MongoScreeningsRepository` the `"screenings"` one — a showtime change
 * writes only `screenings`, so without its own resumable stream a restart drops the
 * showtime edits made while down and only the full reproject catches them (the
 * asymmetry that kept the reproject non-redundant).
 *
 * The store is persistent only in the WORKER (the durable mirror); web /debug + scripts
 * keep none ([[ResumeTokenStore.Ephemeral]]) so an ephemeral viewer's cursor position
 * can't clobber the worker's shared token. Best-effort throughout — a failed load, save or clear only logs; the backstop
 * covers a miss. Persist is time-throttled + fire-and-forget so the driver thread never
 * blocks on a Mongo write per event; a clean shutdown forces one synchronous save so
 * a restart's resume is deterministic.
 */
class ChangeStreamResumeToken(
  streamId: ChangeStreamId,
  store:    ResumeTokenStore,
  // The owner's monotonic clock: what the save throttle times the gap since the last save on.
  stopwatch: tools.Stopwatch
) extends Logging {
  import ChangeStreamResumeToken.Held

  // The position and the generation it belongs to, ONE value so an advance and a clear never interleave.
  private val position = new AtomicReference(Held(0L, None))
  // Saves and clears run one at a time on this writer, in the order they were asked: a clear queued behind
  // a save can never be overtaken by it, and no lock is held across the store's write.
  private val writes   = new tools.concurrent.SerialRunner
  // When the last throttled save went out — none yet, so the first is never throttled.
  private var lastSave: Option[tools.Stopwatch.Started] = None
  // The last save sent: a fire-and-forget one may still be on its way when a clear comes.
  private var lastWrite: scala.concurrent.Future[Unit] = scala.concurrent.Future.unit

  /** The persisted position to reopen from (a restart / prior terminal error): absent when none
   *  was saved, FAILED when it could not be read — which is not "none saved". */
  def load(): tools.ReadOutcome[BsonDocument] = store.load(streamId)

  // How many opens in a row found the saved position unreadable. Only the opening thread
  // (the reopen scheduler, or a registration under the stream's lock) touches it.
  private val unreadableOpens = new java.util.concurrent.atomic.AtomicInteger(0)

  /** Where to open the cursor: the saved position, or "now" when none was saved.
   *
   *  A position that could not be READ is not "none saved": opened at now, the cursor skips every
   *  change since the last save, which then reaches the consumers only through their backstops
   *  (cache rehydrate, sweeper reconcile — hours). So the open is [[ChangeStreamResumeToken.Position.Deferred]]
   *  and the caller retries it on its reopen backoff; only after
   *  [[ChangeStreamResumeToken.MaxDeferredOpens]] deferrals in a row does it open at now — a cursor
   *  that never opens is worse than one that skips — said at WARN, unlike a first-ever open. */
  def openFrom(): ChangeStreamResumeToken.Position = {
    val opening = ChangeStreamResumeToken.opening(load(), unreadableOpens.get(), streamId)
    unreadableOpens.set(opening.unreadableOpens)
    opening.warning.foreach(logger.warn(_))
    opening.position
  }

  // The generation is bumped by every `clear()`. A position is advanced only once its event is APPLIED —
  // on the apply thread, possibly well after delivery — so an event delivered before a
  // clear can finish after it; its stale `generation` is what stops it re-arming the token
  // the clear threw away.

  /** The generation to capture when an event is DELIVERED and hand back to [[advance]]
   *  once it has been applied. */
  def generation: Long = position.get().generation

  /** Record `token` as the position to resume AFTER — call once its event has been
   *  APPLIED, fan-out included. A token delivered before the last [[clear]] is ignored. */
  def advance(token: BsonDocument, deliveredAt: Long): Unit = {
    position.updateAndGet(held => if (deliveredAt == held.generation) held.copy(token = Some(token)) else held)
    ()
  }

  /** A new cursor's acknowledgements: call it with each event's token as the cursor delivers it, in delivery
   *  order; the acknowledgement it returns marks that event applied, and this position is advanced — and saved, on
   *  the throttle — past each contiguous run of applied events ([[tools.AppliedPrefix]]). The generation is captured
   *  at delivery, so an event delivered before a [[clear]] cannot re-arm the token. One per cursor. */
  def acknowledgements(): BsonDocument => (() => Unit) = {
    val prefix = new tools.AppliedPrefix((token, deliveredAt) => { advance(token, deliveredAt); save(ResumeTokenSave.WhenDue) })
    token => prefix.deliver(token, generation)
  }

  /** The position a save would persist now — for specs. */
  private[movies] def current: Option[BsonDocument] = position.get().token

  /** Persist the advanced position. [[ResumeTokenSave.Now]] (clean shutdown) writes SYNCHRONOUSLY so a
   *  restart resumes deterministically; otherwise fire-and-forget + time-throttled. */
  def save(mode: ResumeTokenSave): Unit = {
    def write(): Unit = position.get().token.foreach { token =>
      if (ChangeStreamResumeToken.due(mode, lastSave.map(_.millis))) {
        lastSave = Some(stopwatch.start())
        lastWrite = store.save(streamId, token, mode)
      }
    }
    if (mode == ResumeTokenSave.Now) writes.run(write()) else writes.submit(write())
  }

  /** Drop the token so the next open starts fresh at "now" — for a too-old / invalidated
   *  token (oplog window exceeded), where resuming would loop on the same error. The stored one
   *  is deleted only once the last save sent has landed (bounded): deleted first, a save still in
   *  flight stored the invalid token again. Under the same lock as [[save]], so no save starts
   *  between the wait and the delete. */
  def clear(): Unit = {
    position.updateAndGet(held => Held(held.generation + 1, None))
    writes.run {
      scala.util.Try(scala.concurrent.Await.ready(lastWrite, ChangeStreamResumeToken.SaveLandingWait))
      store.clear(streamId)
    }
  }

  /** What a cursor reading from this position does on its terminal error, logged under the cursor's
   *  `label` to its own `log`: an invalid token is cleared, so the next open starts fresh; any other
   *  error leaves it for the reopen to resume from. The backstop covers the gap either way. */
  def onCursorError(label: String, e: Throwable, log: play.api.Logger): Unit =
    if (ChangeStreamResumeToken.isInvalid(e)) {
      log.warn(s"$label change stream: resume token invalid (${e.getMessage}) — clearing it; " +
        "the next open starts fresh and the backstop resyncs the gap.")
      clear()
    } else
      log.warn(s"$label change stream ended (${e.getMessage}) — a reopen resumes from the " +
        "persisted token; the backstop covers the meantime.")
}

/** When a resume-token save is made: [[Now]] (the clean shutdown's, written synchronously) or [[WhenDue]] (fire-and-forget,
 *  once the throttle has passed). */
enum ResumeTokenSave {
  case Now, WhenDue
}

object ChangeStreamResumeToken {
  /** Is a save due: a [[ResumeTokenSave.Now]] one (the clean shutdown's) always, else once the throttle has passed since the last save sent (`sinceLastSaveMillis`, none before any). */
  def due(mode: ResumeTokenSave, sinceLastSaveMillis: Option[Long]): Boolean =
    mode == ResumeTokenSave.Now || sinceLastSaveMillis.forall(_ >= TokenSaveThrottleMs)

  /** The position to save and the generation (bumped by each clear) it belongs to. */
  private[movies] final case class Held(generation: Long, token: Option[BsonDocument])

  private val TokenSaveThrottleMs = 5000L

  /** How long a [[ChangeStreamResumeToken.clear]] waits for a save still in flight: a write's own timeout. */
  private val SaveLandingWait = scala.concurrent.duration.Duration(5, "seconds")

  /** Where a cursor opens. */
  sealed trait Position
  object Position {
    /** Open now: after `token`, or at "now" when it is `None`. */
    final case class At(token: Option[BsonDocument]) extends Position
    /** Do not open yet — the saved position could not be read; retry on the reopen backoff. */
    case object Deferred extends Position
  }

  /** An open decided: where the cursor opens, the count of unreadable opens in a row after it, and what to warn. */
  final case class Opening(position: Position, unreadableOpens: Int, warning: Option[String])

  /** Where stream `streamId`'s cursor opens on the saved position's `read`, after `unreadableOpens` opens in a row
   *  found it unreadable: the saved position, or "now" when none was saved -- both resetting the count. An unreadable
   *  one defers the open (the count up), until [[MaxDeferredOpens]] deferrals in a row open it at now. */
  def opening(read: tools.ReadOutcome[BsonDocument], unreadableOpens: Int, streamId: ChangeStreamId): Opening = read match {
    case tools.ReadOutcome.Answered(token) => Opening(Position.At(Some(token)), 0, None)
    case tools.ReadOutcome.Absent(_)       => Opening(Position.At(None), 0, None)
    case tools.ReadOutcome.Failed(cause) if unreadableOpens + 1 <= MaxDeferredOpens =>
      Opening(Position.Deferred, unreadableOpens + 1, Some(s"Change stream '$streamId': the saved resume position could not be read " +
        s"(${cause.explain}) — deferring the open to the reopen backoff"))
    case tools.ReadOutcome.Failed(cause) =>
      Opening(Position.At(None), 0, Some(s"Change stream '$streamId': the saved resume position stayed unreadable (${cause.explain}) — " +
        "opening at now; changes made since the last save are recovered only by the backstop"))
  }

  /** Opens deferred in a row on an unreadable position before one opens at now anyway: with the
   *  reopen backoff (1 s, 5 s, 15 s, …) that rides out a blip of about twenty seconds. */
  val MaxDeferredOpens = 3

  /** The errors where KEEPING the token loops for ever — resuming from it can only fail
   *  again, so the next open must start fresh and let the backstop resync the gap.
   *
   *  Two shapes, and the second one cost a full outage:
   *
   *   - `ChangeStreamHistoryLost` (286) — the token fell out of the oplog window.
   *   - `InvalidResumeToken` (260) *"Attempting to resume a change stream using 'resumeAfter'
   *     is not allowed from an invalidate notification"* — a collection drop INVALIDATES the
   *     cursor, and the invalidate event's own token is the last thing `advance` saw, so the
   *     saved position is one the server will never accept. This one carries NO error label,
   *     which is why the integration test that drops the collection is the thing that found
   *     it: with only the label + 280 handled, the reopen loop below just retried it for ever.
   *   - Anything the driver labels `NonResumableChangeStreamError`, in practice
   *     `ChangeStreamFatalError` (280) *"cannot resume stream; the resume token was not
   *     found"*. That is what a token from BEFORE a collection drop/restore becomes: the
   *     2026-08-29 Mongo migration dump-and-restored every collection, so all three
   *     workers booted holding a token that pointed into the pre-restore oplog. This
   *     predicate matched neither the code nor the message, so the token was KEPT, every
   *     open failed the same way, and the movies + screenings change streams were dead
   *     from boot on every country — the read model took zero projections and only
   *     prune deletes, and the site quietly served a shrinking, frozen corpus.
   *
   *  Matched on the driver's error LABEL first because that is the canonical signal (it
   *  covers codes we have not seen yet); the codes and message text are belt-and-braces
   *  for drivers/servers that report one but not the other. */
  def isInvalid(e: Throwable): Boolean = e match {
    case m: com.mongodb.MongoException =>
      m.hasErrorLabel("NonResumableChangeStreamError") ||
        m.getCode == 286 /* ChangeStreamHistoryLost */ ||
        m.getCode == 280 /* ChangeStreamFatalError */ ||
        m.getCode == 260 /* InvalidResumeToken */ ||
        Option(m.getMessage).exists { s =>
          val lower = s.toLowerCase(Locale.ROOT)
          s.contains("ChangeStreamHistoryLost") || s.contains("NonResumableChangeStreamError") ||
            lower.contains("resume of change stream was not possible") ||
            lower.contains("resume token was not found") ||
            lower.contains("not allowed from an invalidate notification")
        }
    case _ => false
  }
}
