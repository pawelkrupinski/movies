package services.identity.vocabulary

import java.time.Clock
import java.util.concurrent.{RejectedExecutionException, ScheduledExecutorService, ScheduledFuture, TimeUnit}

import scala.concurrent.duration.*

import services.movies.MovieChangeStream

/**
 * Runs `run` a short while after it is asked to, as events arrive — the identity projection of what moved (the
 * worker's `services.identityprojection.IdentityProjection.tickChanged`) and the fill of the gaps the model found (`services.lookupfill.LookupFill`):
 * each request pushes the run to `debounce.quiet` after it, never past `debounce.cap` after the first request it gathers
 * (the read model's change debounce, `MovieChangeStream.Debounce`). What an event moved is acted on within the cap, a burst in one run,
 * with no period between.
 *
 * A run that did not settle (a projection refused, failed, a write declined, a film's TMDB details still missing) runs again after
 * a backoff ([[EventTrigger.RetryAfter]], doubling to [[EventTrigger.RetryAtMost]]), which a settled one resets: there is no
 * period to come back on.
 * [[retry]] asks the same of a run made elsewhere (the hourly reconcile).
 *
 * Requests arrive from the model's thread; `run` runs on `scheduler`'s. When a run is due is [[EventBursts]]' pure
 * arithmetic; this class keeps the bursts and schedules — the scheduler adapter (an `adapter scala` row of
 * test/resources/design-rules.tsv).
 */
final class EventTrigger(run: () => Boolean, debounce: MovieChangeStream.Debounce, scheduler: ScheduledExecutorService, clock: Clock)
    extends play.api.Logging {
  import EventTrigger.{Pending, RetryAfter, RetryAtMost, State}

  // The bursts and the backoff, one immutable value changed by compare-and-set; each change numbered, so of two
  // schedules racing to be the pending run, the later-numbered stands and the other is cancelled -- never a monitor.
  private val state   = new tools.concurrent.AtomicState(State(Map.empty, RetryAfter, 0L))
  private val pending = new java.util.concurrent.atomic.AtomicReference(Pending(0L, None))

  /** Run within `debounce` of now, with whatever else asks in the meantime. */
  def request(): Unit = request(debounce)

  /** Run within `window` of now: each window gathers its own burst — pushed `window.quiet` past its last request, never
   *  past `window.cap` after its first — and the run is due when the soonest is, so a long window never postpones a
   *  short one (an agreement answer's, [[EventTrigger.Answer]], beside a scrape's). */
  def request(window: MovieChangeStream.Debounce): Unit = request(window, clock.millis())

  /** [[request]] of the trigger's own debounce at `now`, the epoch millis its caller's unit of work read once. */
  def requestAt(now: Long): Unit = request(debounce, now)

  private def request(window: MovieChangeStream.Debounce, now: Long): Unit = {
    val (change, due) = state.modify { s =>
      val bursts = s.bursts.updated(window, EventBursts.requested(s.bursts.get(window), window, now))
      (s.copy(bursts = bursts, change = s.change + 1), (s.change + 1, EventBursts.dueIn(bursts.values, now)))
    }
    due.foreach(schedule(change, _))
  }

  /** Run after the current backoff, unless a run is already due sooner; the backoff doubles. "Sooner" weighs the
   *  bursts inside the same compare-and-set too: the pending run read before it may be stale, a request having
   *  scheduled a sooner one meanwhile, which this retry, the later change, would otherwise cancel. */
  def retry(): Unit = {
    val now       = clock.millis()
    val pendingIn = pending.get.future.map(_.getDelay(TimeUnit.MILLISECONDS))
    val (change, in) = state.modify { s =>
      val dueIn      = (pendingIn ++ EventBursts.dueIn(s.bursts.values, now)).minOption
      val (in, next) = EventBursts.retried(s.backoff, RetryAtMost, dueIn)
      (s.copy(backoff = next, change = s.change + 1), (s.change + 1, in))
    }
    in.foreach(schedule(change, _))
  }

  /** Run `body` once, `after` from now, on this trigger's scheduler — no claim, no window: a worker's first projection,
   *  which no other projection may wait behind ([[IdentityProjection.tickChanged]] waits for it). */
  def once(after: FiniteDuration)(body: => Unit): Unit = { val _ = submit(after.toMillis)(body) } // none is cancelled once armed

  /** The run `change` asked for, due in `inMillis`, made the pending one unless a later change's already is. */
  private def schedule(change: Long, inMillis: Long): Unit = {
    val mine   = Pending(change, submit(inMillis)(fire(change)))
    val before = pending.getAndAccumulate(mine, (held, offered) => if held.change > offered.change then held else offered)
    (if before.change > change then mine else before).future.foreach(_.cancel(false))
  }

  /** Nothing, once `scheduler` has shut down: the worker is stopping, and a drain's last batch asking for a run
   *  must not throw into the model's `safely`, which would rebuild the whole model from its store on the way out. */
  private def submit(inMillis: Long)(body: => Unit): Option[ScheduledFuture[?]] =
    try Some(scheduler.schedule((() => body): Runnable, inMillis, TimeUnit.MILLISECONDS))
    catch { case _: RejectedExecutionException if scheduler.isShutdown => None }

  /** The run `change` scheduled: the bursts it gathers cleared, the pending run its own no longer. A run that throws is
   *  logged and tried again as one that did not settle: thrown into the scheduler, nothing would ever run it again. */
  private def fire(change: Long): Unit = {
    state.update(_.copy(bursts = Map.empty))
    pending.updateAndGet(p => if p.change == change then p.copy(future = None) else p)
    val settled =
      try run()
      catch { case scala.util.control.NonFatal(e) => logger.warn("event trigger: the run failed; trying it again", e); false }
    if settled then state.update(_.copy(backoff = RetryAfter)) else retry()
  }
}

object EventTrigger {
  private val AnswerQuiet = 1.second
  private val AnswerCap = 5.seconds
  /** Each window's burst since the last run ([[EventBursts]]), the current backoff, and the number of the last change. */
  private final case class State(bursts: Map[MovieChangeStream.Debounce, EventBursts.Burst], backoff: FiniteDuration, change: Long)
  /** The run scheduled, and the number of the change that asked for it. */
  private final case class Pending(change: Long, future: Option[ScheduledFuture[?]])
  /** An answer the identity can be updated by — the agreement's family answers: projected within seconds of it, a
   *  burst of them every few seconds at most. */
  val Answer: MovieChangeStream.Debounce = MovieChangeStream.Debounce(AnswerQuiet, AnswerCap)
  /** How long an unsettled projection waits before it is tried again, and the most that wait doubles to. */
  val RetryAfter: FiniteDuration  = 1.minute
  val RetryAtMost: FiniteDuration = 15.minutes
}
