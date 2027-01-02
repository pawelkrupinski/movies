package tools

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}

import play.api.Logging

/**
 * Run a side-effecting function over a collection with bounded concurrency,
 * blocking until every item is done.
 *
 * The four `*Ratings.refreshAll` walks used to iterate the whole cache
 * serially — hundreds of HTTP round-trips back-to-back, ~90% of the wall-clock
 * spent waiting on a socket. This fans them out across a small pool so the tick
 * finishes in a fraction of the time (and, as an operator-triggered `/tasks`
 * run, doesn't sit on the worker's task lease long enough to be reaped).
 *
 * Like [[ParallelDetailFetch]], each call gets its OWN bounded pool rather than
 * drawing from the shared [[SharedExecutionBudget]]: the caller blocks in
 * `Await` here, and a thread that holds a budget permit while awaiting other
 * budget tasks can deadlock the budget. An own pool sidesteps that entirely.
 *
 * `f` MUST swallow its own per-item failures (the rating walks already wrap
 * each row in `Try`): a throwing `f` fails the whole `Future.sequence`, losing
 * the rest of the batch. `maxConcurrent` is the per-source rate-limit cap —
 * keep it under what the upstream tolerates (Filmweb soft-blocks past ~5).
 */
object BoundedParallel extends Logging {

  /** An item still running this long after a fan-out gave up on it (its `f` threw, nothing interrupted) is an ERROR. */
  private val MapOverdueAfter: FiniteDuration = 1.minute
  /** An interrupted probe still running after a request's whole budget (connect 5 s, read 30 s) ignored its interrupt. */
  private val ProbeOverdueAfter: FiniteDuration = 35.seconds

  /** The one join of every fan-out here: a synchronous caller waits for a future its own pool is running. */
  private def join[A](pending: Future[A]): A = Await.result(pending, Duration.Inf)

  def foreach[A](label: String, items: Iterable[A], maxConcurrent: Int)(f: A => Unit): Unit = { val _ = map(label, items, maxConcurrent)(f) } // each `f` is Unit: only its effect is asked for

  /** `f` of each item, in the items' order, at most `maxConcurrent` at a time. */
  def map[A, B](label: String, items: Iterable[A], maxConcurrent: Int)(f: A => B): Seq[B] = {
    val seq = items.toSeq
    if seq.isEmpty then Seq.empty
    else {
      ExecutorLoan(label, DaemonExecutors.boundedEC(label, maxConcurrent), LoanEnd.FinishSubmitted, MapOverdueAfter) { executionContext =>
        val futures = seq.map(a => Future(f(a))(using executionContext))
        join(Future.sequence(futures)(using implicitly, executionContext))
      }
    }
  }

  /** The first candidate (in the candidates' PRIORITY order, never "whichever answers first") whose `probe` matches.
   *
   *  Built for a probe ladder whose ordering is load-bearing: `MetacriticClient` and `RottenTomatoesClient` walk a
   *  handful of candidate slugs (year-suffixed before bare) where a LATER, wrong-film candidate must never win over an
   *  EARLIER, correct one just because its response arrived first (`MetacriticClientSpec`'s "The Odyssey").
   *  `probe` returning `None` means "not a match, try the next"; throwing means the read itself failed (a block, a
   *  timeout, a 5xx -- not an absence) and propagates once every earlier candidate has been found empty, exactly as a
   *  sequential probe would have aborted there, even if a lower-priority candidate had already matched. The later
   *  candidates are still fired before that failure is seen: the accepted cost of concurrency.
   *
   *  `maxConcurrent` (the three-argument form) bounds the probes in flight, batching the candidates into successive rounds of that size
   *  (a round is evaluated only while no earlier one matched or threw): a probe costing an image download + decode
   *  multiplies peak memory by its candidate count (web-pl's OOM kills racing 5 poster fallbacks, 2026-09-17). The
   *  probes still running once the answer is known are interrupted, not left to finish after the call returned. */
  def firstMatch[C, A](label: String, candidates: Seq[C])(probe: C => Option[A]): Option[A] =
    firstMatch(label, candidates, Int.MaxValue)(probe)

  /** [[firstMatch]] with at most `maxConcurrent` probes in flight, in rounds of that size. */
  def firstMatch[C, A](label: String, candidates: Seq[C], maxConcurrent: Int)(probe: C => Option[A]): Option[A] =
    if candidates.isEmpty then None
    else
      // interrupted on the way out: the list of never-started probes is of no use
      ExecutorLoan(label, DaemonExecutors.virtualThreadEC(label), LoanEnd.Interrupt, ProbeOverdueAfter) { executionContext =>
        candidates.grouped(math.max(1, maxConcurrent)).map { round =>
          round.map(c => Future(probe(c))(using executionContext)).iterator
            .map(join(_))
            .collectFirst { case Some(a) => a }
        }.collectFirst { case Some(a) => a }
      }
}
