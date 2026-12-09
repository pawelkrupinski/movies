package services.tasks

import scala.util.Try

import services.tasktypes.TaskType

/**
 * Runs a claimed task through the handler registered for its type — its outbound requests asked for on
 * the task type's HTTP path ([[TaskDispatch.httpPathOf]]), its wall-clock timed — and settles what it
 * answered ([[TaskSettlement]]).
 */
final class TaskDispatch(handlers: Seq[TaskHandler], settlement: TaskSettlement, stopwatch: tools.Stopwatch) {
  import TaskWorker.PollResult

  private val byType: Map[TaskType, TaskHandler] = handlers.map(h => h.taskType -> h).toMap

  /** How many task types have a handler. */
  def handlerCount: Int = byType.size

  /** Run `task`, claimed by `workerId`. `pool` says whether the pool is shutting down: the stop's
   *  interrupt reaching a handler then hands its task back rather than leaving it leased. */
  def run(task: Task, workerId: WorkerId, pool: => PoolState): PollResult =
    try runHandler(task, workerId, pool)
    catch { case e: InterruptedException => if (pool == PoolState.Stopping) settlement.handBack(task, workerId, 0L) else throw e }

  // `Try` lets an InterruptedException through (it is not NonFatal): the stop's interrupt reaching a handler
  // lands in `run`, and its task is handed back rather than left leased.
  private def runHandler(task: Task, workerId: WorkerId, pool: => PoolState): PollResult =
    settlement.settle(task, workerId,
      byType.get(task.taskType).map(h => stopwatch.timed(Try(h.handle(task)))),
      pool)
}
