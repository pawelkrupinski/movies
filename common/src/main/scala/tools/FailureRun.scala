package tools

/** The failures of one retried operation since it last succeeded: how many, since when, and what the latest one is
 *  to be logged as. Pure: [[FailureRun.failed]] is the whole decision, the holder keeps the value in an atomic
 *  structure and drops it on success.
 *
 *  WHY: a failure the code retries by policy is a WARN per attempt, but one that never stops failing must reach the
 *  app ERROR-rate alert, or a stuck retry is invisible. The ERROR is logged once, where the outcome is known: the
 *  attempt that makes the run [[FailureRun.GiveUpAfterFailures]] failures over [[FailureRun.GiveUpAfterMillis]]. */
final case class FailureRun(count: Int, sinceMillis: Long, attempt: FailureRun.Attempt)

object FailureRun {
  /** What the latest failure is logged as: `Retrying` and `StillFailing` WARN, `GaveUp` ERROR (once per run). */
  enum Attempt derives CanEqual { case Retrying, GaveUp, StillFailing }

  /** Five failures in a row: one blip, or two requests racing a restarting store, is not a stuck retry. */
  val GiveUpAfterFailures: Int = 5

  /** Over one minute: the retries here come per request or per drain (seconds apart), so five of them in a burst
   *  say little; a minute of unbroken failure says the cause is not passing. */
  val GiveUpAfterMillis: Long = 60_000L

  /** `previous` (none after a success) with one more failure at `nowMillis`. */
  def failed(previous: Option[FailureRun], nowMillis: Long): FailureRun = {
    val count   = previous.fold(1)(_.count + 1)
    val since   = previous.fold(nowMillis)(_.sinceMillis)
    val over    = count >= GiveUpAfterFailures && nowMillis - since >= GiveUpAfterMillis
    val settled = previous.exists(_.attempt != Attempt.Retrying)
    val attempt = if settled then Attempt.StillFailing else if over then Attempt.GaveUp else Attempt.Retrying
    FailureRun(count, since, attempt)
  }
}
