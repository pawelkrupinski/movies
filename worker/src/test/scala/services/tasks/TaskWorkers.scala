package services.tasks

import settings.WorkerPoolSize
import tools.{ThreadPools, TickRecorder}

import java.time.Clock
import scala.concurrent.duration._

/** A [[TaskWorker]] assembled from its parts — dispatch, settlement, lease reaper — the way the worker's wiring
 *  assembles it, every setting defaulted as the parts default it: what the specs build a pool with. */
object TaskWorkers {

  def apply(
    queue:             TaskConsumer,
    handlers:          Seq[TaskHandler],
    processingTimeout: TaskWorker.ProcessingTimeout = TaskWorker.ProcessingTimeout(5.minutes),
    retryBackoff:      TaskWorker.RetryBackoff = TaskWorker.RetryBackoff(2.seconds),
    idleBackstop:      TaskWorker.IdleBackstop = TaskWorker.IdleBackstop(30.seconds),
    poolSize:          WorkerPoolSize = WorkerPoolSize(TaskWorker.DefaultPoolSize),
    reapInterval:      TaskWorker.ReapInterval = TaskWorker.ReapInterval(30.seconds),
    maxAttempts:       TaskWorker.MaxAttempts = TaskWorker.MaxAttempts(TaskWorker.DefaultMaxAttempts),
    onCompleted:       Task => Unit = _ => (),
    onDropped:         Task => Unit = _ => (),
    observer:          TaskObserver = TaskObserver.NoOp,
    stopGrace:         FiniteDuration = TaskWorker.StopGrace,
    clock:             Clock,
    ticks:             TickRecorder = TickRecorder.Unrecorded,
    threadPools:       ThreadPools = _root_.tools.ThreadPools.Unmanaged,
    sleep:             FiniteDuration => Unit = _root_.tools.Sleep.Blocking,
    stopwatch:         tools.Stopwatch = _root_.tools.SpecStopwatch.Frozen
  ): TaskWorker = {
    val settlement = new TaskSettlement(queue, observer, maxAttempts, onCompleted, onDropped, clock)
    new TaskWorker(queue, new TaskDispatch(handlers, settlement, stopwatch),
      new TaskLeaseReaper(queue, reapInterval, clock, ticks, threadPools.scheduler("task-reaper")),
      processingTimeout, retryBackoff, idleBackstop, poolSize, observer, stopGrace, clock, sleep, stopwatch, threadPools)
  }
}
