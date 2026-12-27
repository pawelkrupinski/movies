package tools.concurrent

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.Try

/**
 * The one re-read a [[BackgroundRefreshed]] has in flight. An ask joins it, or claims the slot and
 * answers with what `claimed` gives; the claim is published the moment it is won, so an ask that
 * lost it may have joined already, and it completes with `claimed`'s answer whatever that is (a
 * claim answered by a read that landed meanwhile once orphaned its joiners for good: a cold get
 * waited its 70 s, the Dev warm-up ticker's Await timed out and every later tick with it).
 *
 * `claimed` gets `release`, which frees the slot: called before its answer completes, so an ask
 * woken by that answer can claim the next read. The slot is freed on completion too, for an answer
 * that never ran the code calling `release` (a read the executor refused).
 */
private[concurrent] final class InFlightRead[A] {
  private val slot = new AtomicReference[Option[Future[A]]](None)

  def joinOrClaim(claimed: (() => Unit) => Future[A]): Future[A] = {
    val promise = Promise[A]()
    val marker  = Some(promise.future)
    if slot.compareAndSet(None, marker) then {
      val release = () => { slot.compareAndSet(marker, None); () }
      promise.completeWith(Try(claimed(release)).fold(Future.failed, identity))
      promise.future.onComplete(_ => release())(using ExecutionContext.parasitic)
      promise.future
    } else slot.get().getOrElse(joinOrClaim(claimed))
  }
}
