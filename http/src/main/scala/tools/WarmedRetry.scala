package tools

/**
 * A read retried once after warming a session (a cookie, a token): the cold attempt's failure is the refusal a warm
 * session cures, so it is no error by itself, and neither is a refused warm-up when the retry answers. When the retry
 * fails too, the error it throws CARRIES the cold failure and the warm-up's as suppressed exceptions, so the caller's one
 * failure (the scrape's, the retry's) says all three instead of the last alone. Only `Exception`s are retried; an
 * error propagates at once.
 */
object WarmedRetry {

  /** `attempt`; on its failure, `warm` (given the cold failure) and `attempt` once more. */
  def apply[T, W](attempt: => T)(warm: Exception => W): T =
    try attempt
    catch { case cold: Exception => retried(attempt, cold, warmFailure(warm(cold))) }

  private def warmFailure[W](warm: => W): Option[Exception] =
    try { val _ = warm; None } // only whether warming threw
    catch { case refused: Exception => Some(refused) }

  private def retried[T](attempt: => T, cold: Exception, warmFailure: Option[Exception]): T =
    try attempt
    catch {
      case again: Exception =>
        (Seq(cold) ++ warmFailure).filterNot(_ eq again).foreach(again.addSuppressed)
        throw again
    }
}
