package tools

import java.util.concurrent.{ConcurrentLinkedQueue, ExecutorService, ScheduledExecutorService, TimeUnit}

import scala.concurrent.ExecutionContextExecutorService
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters._

/** [[ThreadPools]] for a spec. */
object SpecThreadPools {

  /** Every scheduler asked for is `stepped` (a [[ManualScheduler]], say), whatever its name; the other pools are
   *  [[ThreadPools.Unmanaged]]. */
  def scheduling(stepped: ScheduledExecutorService): ThreadPools = new ThreadPools {
    def scheduler(name: String, threads: Int): ScheduledExecutorService = stepped
    def virtualThreadEC(name: String): ExecutionContextExecutorService = ThreadPools.Unmanaged.virtualThreadEC(name)
    def singleThreadExecutor(name: String, queueCapacity: Int): ExecutorService =
      ThreadPools.Unmanaged.singleThreadExecutor(name, queueCapacity)
  }

  /** [[ThreadPools.Unmanaged]], keeping every virtual-thread executor it hands out so a spec can wait for that work
   *  to END. A virtual thread is in no `Thread.getAllStackTraces`, so looking for it by name sees nothing. */
  def tracking(): TrackingThreadPools = new TrackingThreadPools

  final class TrackingThreadPools extends ThreadPools {
    private val virtualExecutors = new ConcurrentLinkedQueue[ExecutionContextExecutorService]()

    def scheduler(name: String, threads: Int): ScheduledExecutorService = ThreadPools.Unmanaged.scheduler(name, threads)
    def virtualThreadEC(name: String): ExecutionContextExecutorService = {
      val executor = ThreadPools.Unmanaged.virtualThreadEC(name)
      virtualExecutors.add(executor)
      executor
    }
    def singleThreadExecutor(name: String, queueCapacity: Int): ExecutorService =
      ThreadPools.Unmanaged.singleThreadExecutor(name, queueCapacity)

    /** Shuts every virtual-thread executor handed out so far and waits for the work already given to it: true when it
     *  all ended within `within`. */
    def virtualWorkEnded(within: FiniteDuration): Boolean =
      virtualExecutors.asScala.forall { executor =>
        executor.shutdown()
        executor.awaitTermination(within.toMillis, TimeUnit.MILLISECONDS)
      }
  }
}
