package services.readmodel

/**
 * What [[ReadModelStreams.coldRetryTick]] does on one tick, decided over values already read: the reopen backoff, in
 * cold-retry ticks. A stream reopened into an outage that is still on dies again, and each reopen pays a full reload --
 * so the waits double (1, 3, 7, ... ticks) up to the backstop's interval, and reset once a tick finds both streams
 * live. A checkpoint that could not be taken is no attempt: it reloads and opens nothing, so the next tick tries again.
 * Pure: the keeper reads its model and streams, asks [[ColdRetryTick.decide]] and does what the [[ColdRetryTick.Step]] says.
 */
object ColdRetryTick {

  /** The reopen backoff: attempts made so far, and the ticks still to wait before the next one. */
  final case class Backoff(attempts: Int, ticksUntilReopen: Int) {
    /** One tick spent waiting. */
    def held: Backoff = copy(ticksUntilReopen = ticksUntilReopen - 1)

    /** A reopen attempted: one attempt further along, waiting out the doubled interval, capped at `maxTicks`. */
    def reopened(maxTicks: Long): Backoff = {
      val next = attempts + 1
      Backoff(next, math.min((1L << math.min(next, 30)) - 1, maxTicks).toInt)
    }
  }

  object Backoff {
    val Fresh: Backoff = Backoff(0, 0)
  }

  /** What the tick does. */
  enum Step {
    /** A dead stream, the backoff spent: reopen from a fresh checkpoint. */
    case Reopen
    /** A dead stream, still backing off: read again only if the model has never hydrated (`coldReload`). */
    case Hold(coldReload: Boolean)
    /** Both streams live, the model never hydrated: read the corpus. */
    case ColdRead
    /** Both streams live, the writes made while they were down unread: read again. */
    case CatchUp
    /** Both streams live and the model warm: nothing to do. */
    case Idle
  }

  /** The tick's step and the backoff after it (a tick that finds both streams live resets it). */
  final case class Decision(step: Step, backoff: Backoff)

  /** Whether both change streams are open and live. */
  enum Streams { case Live, Down }

  /** What the model has read: never the corpus whole (`Cold`), a warm model owed a read of the writes made while the
   *  streams were down (`CatchUpOwed`), or up to date (`Warm`). */
  enum ModelReads derives CanEqual { case Cold, CatchUpOwed, Warm }

  def decide(streams: Streams, backoff: Backoff, model: ModelReads): Decision = streams match {
    case Streams.Down =>
      if backoff.ticksUntilReopen > 0 then Decision(Step.Hold(coldReload = model == ModelReads.Cold), backoff.held)
      else Decision(Step.Reopen, backoff)
    case Streams.Live =>
      val step = model match {
        case ModelReads.Cold        => Step.ColdRead
        case ModelReads.CatchUpOwed => Step.CatchUp
        case ModelReads.Warm        => Step.Idle
      }
      Decision(step, Backoff.Fresh)
  }

  /** What a read of the stream checkpoint means for the keeper: nothing to replay from, or the position to replay from
   *  (None: a standalone has none, and its streams open without one). */
  enum Checkpoint {
    case Unavailable(cause: tools.ReadFailure)
    case Taken(position: Option[StreamCheckpoint])
  }

  def checkpointOf(read: tools.ReadOutcome[StreamCheckpoint]): Checkpoint = read match {
    case tools.ReadOutcome.Failed(cause) => Checkpoint.Unavailable(cause)
    case outcome                         => Checkpoint.Taken(outcome.answered)
  }

  /** The checkpoint-failure log line's tail: how many ticks the throttle held back since the last line. */
  def heldSuffix(held: Long): String = if held > 0 then s" ($held more failed since the last line)" else ""
}
