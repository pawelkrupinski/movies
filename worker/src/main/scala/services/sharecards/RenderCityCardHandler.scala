package services.sharecards

import models.CitySlug
import services.tasks.{HandlerOutcome, Task, TaskHandler}
import services.tasktypes.TaskType

/** `RenderCityCard`: render the city's card when it is due. A failure is retried, then given up —
 *  the city keeps its old card, or the country's home card while it has none. */
class RenderCityCardHandler(service: CityCardService, maxAttempts: Int = 3) extends TaskHandler {
  val taskType: TaskType = TaskType.RenderCityCard
  def handle(task: Task): HandlerOutcome =
    RenderCityCardHandler.outcomeOf(task.payload.get(CityCardService.CityKey).map(CitySlug(_)).flatMap(service.renderIfDue), task.attempts, maxAttempts)
}

object RenderCityCardHandler {
  /** What the task does with a render's `outcome` (None: no city to render) on its `attempts`-th try. */
  def outcomeOf(outcome: Option[String], attempts: Int, maxAttempts: Int): HandlerOutcome = outcome match {
    case Some(ShareCardMetrics.CityOutcome.Failed) if attempts < maxAttempts => HandlerOutcome.Reschedule(Some("the city card could not be drawn"))
    case Some(_) => HandlerOutcome.Done
    case None    => HandlerOutcome.Skipped
  }
}
