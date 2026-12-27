package tools.concurrent

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.{Failure, Success}
import scala.util.control.NonFatal

/**
 * A value read from somewhere slow and served from memory: [[get]] answers from the last value at once and, when the
 * caller judges it stale, starts ONE background re-read (never two at once), so the next caller sees a current one.
 * Only a caller with no value yet waits, for the read under way. The sibling of [[ExpiringSnapshot]] for a refresh that
 * runs on its own thread instead of the caller's.
 *
 * It reads no clock: the caller decides staleness (`isStale`, over a time it read once for the call) and hands the
 * `read`. A failed re-read keeps the last value and goes to `onFailure`; a failed FIRST read throws to the waiting
 * caller. `onRead` runs once per successful read, after the waiting caller is released, never on its time.
 */
final class BackgroundRefreshed[A](awaitFirst: FiniteDuration, onRead: A => Unit, onFailure: Throwable => Unit)
                                  (using ec: ExecutionContext) {

  private val current  = new AtomicReference[Option[A]](None)
  private val inFlight = new InFlightRead[A]

  /** Start from `value` unless one is held already: what a previous run left behind. */
  def seed(value: A): Unit = {
    current.compareAndSet(None, Some(value))
    ()
  }

  def peek: Option[A] = current.get()

  /** The value; stale ones are served at once and re-read behind, none yet is awaited. `awaitFirst` sits above the
   *  reads' own timeouts, so an inner timeout fires (and logs) first. */
  def get(isStale: A => Boolean)(read: => A): A = {
    val seen = current.get()
    seen.fold(Await.result(refresh(seen)(read), awaitFirst)) { value =>
      if isStale(value) then { val _ = refresh(seen)(read) } // served stale meanwhile: its outcome reaches onRead / onFailure
      value
    }
  }

  /** Start a re-read when there is no value or it is stale; completes when that re-read does (at once when none was
   *  needed, whatever its outcome), so a caller warming several can do them one at a time. */
  def refreshIf(isStale: A => Boolean)(read: => A): Future[Unit] = {
    val seen = current.get()
    if seen.forall(isStale) then refresh(seen)(read).map(_ => ()).recover { case NonFatal(_) => () }
    else Future.unit
  }

  /** Re-read for a caller that judged `seen` (what [[current]] held when it looked) stale. */
  private def refresh(seen: Option[A])(read: => A): Future[A] =
    inFlight.joinOrClaim { release =>
      val now = current.get()
      // A read that landed after the caller looked has answered its staleness already: another now read
      // twice for one stale snapshot.
      now match {
        case Some(landed) if now ne seen =>
          release()
          Future.successful(landed)
        case _ =>
          val reread = Future {
            // Over before the future completes, on the read's own thread: a callback queued after
            // completion left a window in which a stale ask joined the FINISHED read and started none.
            try {
              val fresh = read
              // Published before the future completes, so a caller woken by it already sees it.
              current.set(Some(fresh))
              fresh
            } finally release()
          }
          reread.onComplete {
            case Success(fresh)     => onRead(fresh)
            case Failure(exception) => onFailure(exception)
          }
          reread
      }
    }
}
