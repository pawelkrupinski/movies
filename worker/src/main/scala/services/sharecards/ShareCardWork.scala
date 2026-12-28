package services.sharecards

import models.CardId

import scala.util.chaining.*

import models.{DomainEvent, TaskFinished}
import services.tasks.{HandlerOutcome, Task, TaskWork}
import models.TaskType

/** `RenderShareCard`: draw the card its payload describes. A card whose every poster failed is
 *  retried (a cinema origin's outage passes), then given up — the web keeps the fallback. */
class RenderShareCardWork(service: ShareCardService, maxAttempts: Int = 3) extends TaskWork {
  val taskType: TaskType = TaskType.RenderShareCard
  def handle(task: Task): HandlerOutcome =
    ShareCardInputs.fromPayload(task.payload).fold[HandlerOutcome](HandlerOutcome.Skipped) { inputs =>
      service.renderIfLatest(inputs, ShareCardService.reasons(task.payload), RenderMode.fromPayload(task.payload),
        askedAt = task.payload.get(ShareCardService.AskedAtKey).flatMap(_.toLongOption).map(java.time.Instant.ofEpochMilli)
      ).pipe(RenderShareCardWork.outcomeOf(_, task.attempts, maxAttempts))
    }
}

object RenderShareCardWork {
  /** What the task does with a render's `outcome` on its `attempts`-th try. */
  def outcomeOf(outcome: String, attempts: Int, maxAttempts: Int): HandlerOutcome = outcome match {
    case ShareCardMetrics.Outcome.Failed if attempts < maxAttempts => HandlerOutcome.Reschedule(Some("the card could not be drawn"))
    case ShareCardMetrics.Outcome.Superseded                       => HandlerOutcome.Skipped
    case _                                                         => HandlerOutcome.Done
  }
}

/** What a `PruneShareCards` pass does: the full daily prune, or the budget alone. */
enum PruneMode derives CanEqual { case Daily, Budget }

/** `PruneShareCards`: the daily prune, or (`mode=budget`) the budget alone. */
class PruneShareCardsWork(janitor: ShareCardJanitor) extends TaskWork {
  val taskType: TaskType = TaskType.PruneShareCards
  def handle(task: Task): HandlerOutcome = {
    val _ = // the report is logged by the janitor
      if task.payload.get(PruneShareCardsWork.ModeKey).contains(PruneShareCardsWork.Budget) then janitor.enforceBudget()
      else janitor.prune()
    HandlerOutcome.Done
  }
}

object PruneShareCardsWork {
  val ModeKey = "mode"
  val Daily   = "daily"
  val Budget  = "budget"
}

/** `ReleaseShareCardHold`: a first-publish hold has run out — publish whatever it still holds. */
class ReleaseShareCardHoldWork(releaseExpiredHolds: () => Unit) extends TaskWork {
  val taskType: TaskType = TaskType.ReleaseShareCardHold
  def handle(task: Task): HandlerOutcome = { releaseExpiredHolds(); HandlerOutcome.Done }
}

/**
 * What a finished render sets off, on the task framework's completion event: re-project the film,
 * so its `web_movies` document points at the new card — and, for a card the first-publish gate is
 * holding, publishes the film. A first card that could not be made at all ends its hold at once —
 * unless a newer request superseded it (`superseded`): that request's render ends the hold.
 */
class ShareCardFollowUp(store: ShareCardStore, superseded: ShareCardInputs => Boolean,
                        refresh: CardId => Unit, releaseHold: CardId => Unit) {
  def onTaskFinished: PartialFunction[DomainEvent, Unit] = {
    case TaskFinished(TaskType.RenderShareCard, _, payload) =>
      ShareCardInputs.fromPayload(payload).foreach(followUp(_, RenderMode.fromPayload(payload)))
  }

  private def followUp(inputs: ShareCardInputs, mode: RenderMode): Unit = {
    val next = ShareCardFollowUp.after(store.version(store.cardPath(inputs.filmId)), inputs, mode, superseded(inputs))
    next match {
      case ShareCardFollowUp.Next.Refresh     => refresh(inputs.filmId)
      case ShareCardFollowUp.Next.ReleaseHold => releaseHold(inputs.filmId)
      case ShareCardFollowUp.Next.Nothing     => ()
    }
  }
}

object ShareCardFollowUp {
  /** What a finished render sets off: re-project its film, end its film's hold, or nothing. */
  enum Next {
    case Refresh, ReleaseHold, Nothing
  }

  /** What a finished render of `inputs` sets off, given `onDisk`, the version of the film's card now: a card of the
   *  render's own inputs re-projects the film; otherwise a first card that could not be made ends its hold, unless
   *  a newer request `superseded` it. */
  def after(onDisk: Option[String], inputs: ShareCardInputs, mode: RenderMode, superseded: => Boolean): Next =
    if onDisk.exists(inputs.acceptableVersions.contains) then Next.Refresh
    else if mode == RenderMode.FirstCard && !superseded then Next.ReleaseHold
    else Next.Nothing
}
