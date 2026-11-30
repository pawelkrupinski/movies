package services.identity.vocabulary

import scala.concurrent.duration.FiniteDuration

import services.movies.MovieChangeStream

/**
 * When an [[EventTrigger]]'s run is due, worked out from its requests' times alone (in epoch millis): each window
 * gathers its own BURST — pushed `window.quiet` past its last request, never past `window.cap` after its first — and the
 * run is due when the soonest burst is. The trigger keeps the bursts and schedules; this decides.
 */
object EventBursts {
  /** One window's burst since the last run: its first request (`since`) and when it is due. */
  final case class Burst(since: Long, due: Long)

  /** The burst `previous` (none: a request opening one) becomes once asked again at `now` under `window`. */
  def requested(previous: Option[Burst], window: MovieChangeStream.Debounce, now: Long): Burst = {
    val since = previous.fold(now)(_.since)
    Burst(since, math.min(now + window.quiet.toMillis, since + window.cap.toMillis))
  }

  /** How long from `now` until the soonest of `bursts` is due, never negative; none for no burst. */
  def dueIn(bursts: Iterable[Burst], now: Long): Option[Long] =
    bursts.iterator.map(_.due).minOption.map(due => math.max(0L, due - now))

  /** A retry asked under `backoff`, while a run is pending in `pending` millis (none: nothing pending): when to run, if
   *  sooner than what is pending, and the backoff after it, doubled up to `atMost`. */
  def retried(backoff: FiniteDuration, atMost: FiniteDuration, pending: Option[Long]): (Option[Long], FiniteDuration) = {
    val in = backoff.toMillis
    (Option.when(pending.forall(_ > in))(in), (backoff * 2).min(atMost))
  }
}
