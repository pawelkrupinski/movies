package tools

import java.util.concurrent.{AbstractExecutorService, ExecutorService, Executors, LinkedBlockingQueue, RejectedExecutionException, RejectedExecutionHandler, ScheduledExecutorService, Semaphore, ThreadFactory, ThreadPoolExecutor, TimeUnit}

import scala.concurrent.{ExecutionContext, ExecutionContextExecutorService}

/**
 * Factories for background execution contexts and schedulers used across the
 * app. Both flavours produce daemon-flagged threads — the JVM doesn't wait on
 * them at shutdown — and follow a consistent `${name}-N` naming scheme so
 * thread dumps and logs stay readable.
 *
 * `virtualThreadEC` returns an [[ExecutionContextExecutorService]] — a Scala
 * `ExecutionContext` (for `Future { … }(executionContext)` call sites) that's also a
 * lifecycle-bearing `ExecutorService` (`shutdown()` / `awaitTermination(...)`
 * for `Stoppable.stop`). Backed by `newThreadPerTaskExecutor` with a virtual-
 * thread factory: every task gets its own virtual thread, the JVM scheduler
 * multiplexes them onto the small carrier pool, and we no longer cap
 * concurrency at the thread count. Rate-limit-sensitive call sites (TMDB,
 * Filmweb, scraped cinema sites) still enforce their throttle at the HTTP
 * layer — virtual threads are cheap to create, but the upstream still 429s.
 */
object DaemonExecutors {

  /** Virtual-thread-per-task EC + ExecutorService. Threads are virtual
   *  (so daemon by definition — virtual threads never keep the JVM alive)
   *  and named `${name}-N`. */
  def virtualThreadEC(name: String): ExecutionContextExecutorService =
    ExecutionContext.fromExecutorService(dropRejectedAfterShutdown(virtualThreadExecutor(name)))

  /** Wrap `es` so a submission rejected *because it has already been shut
   *  down* is silently dropped instead of thrown. In `Wiring.stop` the ordered
   *  cascade-drain races against still-completing background `Future` chains:
   *  a stage finishing on a drained pool synchronously schedules its
   *  continuation back onto that same (now shut-down) pool. The resulting
   *  `RejectedExecutionException` has nowhere to go — a terminal callback has no
   *  downstream promise to absorb it, so it reaches the EC's failure reporter
   *  (logback in prod) — and floods the logs with one stack trace per dangling
   *  continuation. For a thread-per-task executor a rejection can only mean
   *  "already shut down" (there's no bounded queue to overflow), so dropping it
   *  once `isShutdown` holds is benign; any other rejection is re-thrown.
   *
   *  Dropped means CANCELLED when the task is a `Future` (a `submit` / `invokeAll` wraps every task
   *  in one): left incomplete, its waiter — `submit(...).get()`, or an `invokeAll` (the identity
   *  prefetch's) — waited forever on a task nothing would ever run.
   *
   *  The same holds for every task `shutdownNow` hands back: drained from the queue, it will never
   *  run either. A producer waiting for room ([[WhenFull.WaitForRoom]]) can land its task in the
   *  queue between the two passes of `ThreadPoolExecutor`'s drain, so the drain — not the producer's
   *  own take-back — holds it; cancelled here, whoever called `shutdownNow`. */
  private[tools] def dropRejectedAfterShutdown(es: ExecutorService): ExecutorService =
    new DelegatingExecutorService(es) {
      override def execute(command: Runnable): Unit =
        try es.execute(command)
        catch { case _: RejectedExecutionException if es.isShutdown => cancelUnrun(command) }
      override def shutdownNow(): java.util.List[Runnable] = {
        val drained = es.shutdownNow()
        drained.forEach(cancelUnrun)
        drained
      }
    }

  /** Release whoever waits on `task`, which will never run: cancelled when it is a `Future`; failed
   *  with a `CancellationException` when it is a Scala promise (a `Future { }` or a stage of one is
   *  scheduled as a promise that is itself the Runnable); reached through a wrapper ([[Wrapped]]);
   *  a bare `Runnable` has no waiter to release. */
  private[tools] def cancelUnrun(task: Runnable): Unit =
    releaseWaiter(task, new java.util.concurrent.CancellationException("never run: its executor was shut down"))

  @scala.annotation.tailrec
  private def releaseWaiter(task: Runnable, reason: Throwable): Unit = task match {
    case future: java.util.concurrent.Future[?] => future.cancel(false): Unit
    case promise: scala.concurrent.Promise[?]   => promise.tryFailure(reason): Unit
    case wrapped: Wrapped                       => releaseWaiter(wrapped.command, reason)
    case _                                      => ()
  }

  /** A task around another, `command`, whose waiter is the one to release. */
  private sealed trait Wrapped extends Runnable { def command: Runnable }

  /** `es`, with a task that ends in a throw failing its waiter with it. A Scala `Future { }` completes on a `NonFatal`
   *  throw only: an interrupt or a fatal error (an `OutOfMemoryError`, a `LinkageError`) ended the thread and left the
   *  future incomplete, its `Await` waiting for ever (Record scrape fixtures #248, a Rotten Tomatoes slug probe). */
  private def failingWaiters(es: ExecutorService): ExecutorService =
    new DelegatingExecutorService(es) {
      override def execute(command: Runnable): Unit = es.execute(new FailsWaiter(command))
    }

  private final class FailsWaiter(val command: Runnable) extends Wrapped {
    override def run(): Unit = AnyThrowable.rethrownAfter(command.run())(releaseWaiter(command, _))
  }

  /** Virtual-thread EC capped at `maxConcurrent` tasks running at once. Use
   *  when the upstream rate-limits or load-tests poorly past a small number
   *  of concurrent requests (Filmweb, scraped detail pages, …). Each task
   *  parks on a [[Semaphore]] before running; virtual threads park cheaply,
   *  so blocked tasks cost nothing. Falls back to plain `virtualThreadEC`
   *  semantics when `maxConcurrent <= 0`.
   *
   *  This is the single-consumer shortcut for [[SharedExecutionBudget]] —
   *  when several services need to share ONE cap across them all, build a
   *  `SharedExecutionBudget` and call `.executionContext(...)` per service instead. */
  def boundedEC(name: String, maxConcurrent: Int): ExecutionContextExecutorService =
    new SharedExecutionBudget(maxConcurrent).executionContext(name)

  /** Wrap `underlying` so every submitted task acquires a permit from
   *  `permits` before running and releases it after — capping how many run at
   *  once to the semaphore's size. Shared by [[boundedEC]] and
   *  [[SharedExecutionBudget]] so the gating logic lives in one place. */
  private[tools] def semaphoreGated(underlying: ExecutorService, permits: Semaphore): ExecutorService =
    new DelegatingExecutorService(underlying) {
      override def execute(command: Runnable): Unit = underlying.execute(new PermitGated(command, permits))
    }

  /** `command`, run once a permit is taken from `permits`. Interrupted while parked for one —
   *  `shutdownNow` — the task never runs: cancelled ([[cancelUnrun]] reaches through this wrapper,
   *  and through a second gate's), so its waiter is released rather than left on a future nothing
   *  will ever complete. */
  private final class PermitGated(val command: Runnable, permits: Semaphore) extends Wrapped {
    override def run(): Unit = {
      val acquired = try { permits.acquire(); true }
                     catch { case _: InterruptedException => cancelUnrun(command); Thread.currentThread().interrupt(); false }
      if acquired then try command.run() finally permits.release()
    }
  }

  // A ThreadFactory must build a Thread: the factory below is the executor's, not a hand-managed thread.
  private[tools] def virtualThreadExecutor(name: String): ExecutorService =
    failingWaiters(Executors.newThreadPerTaskExecutor(Thread.ofVirtual().name(s"$name-", 0L).factory()))

  /** A caller-runs `ExecutorService`: every submitted task executes INLINE on
   *  the calling thread during `execute`, so a `submit(...).get(...)` round-trip
   *  never spawns a thread and can never time out (the task is already done by
   *  the time `get` is called). Used by the deterministic test harness so a
   *  decorator that hands work to an executor ([[services.cinemas.common.AdaptiveTimeoutScraper]])
   *  stays single-threaded and order-stable — no thread-pool race for the
   *  determinism specs to shuffle. Production uses [[virtualThreadEC]] instead,
   *  where a real timeout can fire. */
  def directExecutor(): ExecutorService =
    new AbstractExecutorService {
      private val stopped = new java.util.concurrent.atomic.AtomicBoolean(false)
      override def execute(command: Runnable): Unit = command.run()
      override def shutdown(): Unit = stopped.set(true)
      override def shutdownNow(): java.util.List[Runnable] = { stopped.set(true); java.util.Collections.emptyList() }
      override def isShutdown: Boolean = stopped.get
      override def isTerminated: Boolean = stopped.get
      override def awaitTermination(timeout: Long, unit: TimeUnit): Boolean = true
    }

  /** Single-thread scheduled executor with a daemon platform thread named
   *  `name`. Schedulers stay platform-threaded — their job is firing a
   *  Runnable on a timer, and `Future`/EC has no stdlib equivalent for
   *  `scheduleAtFixedRate`. The scheduled Runnable typically just hands work
   *  back to a `virtualThreadEC` (`executionContext.execute(() => …)` or
   *  `Future(...)(executionContext)`), so the scheduler thread doesn't block on the work
   *  itself. */
  def scheduler(name: String): ScheduledExecutorService = scheduler(name, threads = 1)

  /** [[scheduler]] on `threads` daemon platform threads, each named `name`. */
  def scheduler(name: String, threads: Int): ScheduledExecutorService =
    Executors.newScheduledThreadPool(threads, daemonPlatform(name))

  /** A pool of `threads` threads (daemon platform threads named `name`, or virtual threads named
   *  `name-N`) whose queue holds at most `queueCapacity` waiting tasks; a task submitted to a full
   *  queue is handled as `whenFull` says. The one place a fixed pool is built: `Executors.newFixed…`
   *  queues without bound, so a producer outrunning the pool grew it until the heap was gone, each
   *  queued task retaining what it closed over.
   *
   *  Pick `whenFull` by what the producer can afford: [[WhenFull.RunOnCaller]] when it may be slowed
   *  and order does not matter (fan-out work), [[WhenFull.WaitForRoom]] when order must be kept
   *  ([[singleThreadExecutor]]). In a wiring, register it:
   *  `managedResources.executor("x")(DaemonExecutors.boundedPool("x", 4, 1_000, WhenFull.RunOnCaller))`. */
  def boundedPool(name: String, threads: Int, queueCapacity: Int, whenFull: WhenFull): ExecutorService =
    pool(name, threads, queueCapacity, whenFull, daemonPlatform(name))

  /** [[boundedPool]] whose `threads` workers are virtual threads. */
  def boundedVirtualPool(name: String, threads: Int, queueCapacity: Int, whenFull: WhenFull): ExecutorService =
    pool(name, threads, queueCapacity, whenFull, Thread.ofVirtual().name(s"$name-", 0L).factory())

  private def pool(name: String, threads: Int, queueCapacity: Int, whenFull: WhenFull, factory: ThreadFactory): ExecutorService = {
    require(threads > 0 && queueCapacity > 0, s"$name: threads ($threads) and queue capacity ($queueCapacity) must be positive")
    dropRejectedAfterShutdown(failingWaiters(new ThreadPoolExecutor(threads, threads, 0L, TimeUnit.MILLISECONDS,
      new LinkedBlockingQueue[Runnable](queueCapacity), factory, whenFull.handler)))
  }

  private def daemonPlatform(name: String): ThreadFactory = { r =>
    Thread.ofPlatform().name(name).daemon(true).unstarted(r)
  }

  /** Single daemon platform thread with a FIFO queue, named `name`. Use to move
   *  ORDERED, potentially-blocking work off a thread that must not block —
   *  notably the Mongo driver's Netty I/O event loops: running the change-stream
   *  apply (a blocking stitch read + the synchronized read-model projection) on
   *  those loops made them contend and spin their wakeup eventfds, flooring the
   *  worker's CPU credit. A single thread keeps change events applied strictly in
   *  order; blocking on it is fine — that's the point, it isn't an I/O loop.
   *
   *  Its queue holds at most `queueCapacity` tasks, and a producer that finds it full WAITS for
   *  room ([[WhenFull.WaitForRoom]]) — running the task on the caller would break the order this
   *  thread exists to keep. Size it above what the producer can have outstanding (the change-stream
   *  caller bounds itself with a demand window, [[services.movies.ChangeStreamDemand]]), so the
   *  wait is a backstop that never engages while the producer keeps its own bound. */
  def singleThreadExecutor(name: String, queueCapacity: Int): ExecutorService =
    boundedPool(name, threads = 1, queueCapacity, WhenFull.WaitForRoom)
}

/** What a [[DaemonExecutors.boundedPool]] does with a task submitted while its queue is full. A
 *  pool already shut down drops it either way ([[DaemonExecutors.dropRejectedAfterShutdown]]). */
enum WhenFull(val handler: RejectedExecutionHandler) {
  /** The submitting thread runs it: the producer is slowed to the pool's pace, and order is not kept.
   *  Not `CallerRunsPolicy`, which DISCARDS a task once the pool is shut down — silently, so the drop
   *  could not cancel it, and its waiter waited forever. */
  case RunOnCaller extends WhenFull((task: Runnable, pool: ThreadPoolExecutor) =>
    if pool.isShutdown then throw new RejectedExecutionException("shut down")
    else task.run())
  /** The submitting thread waits until the queue has room: order is kept, the producer blocks.
   *  Room can come from the pool shutting down — `shutdownNow` drains the queue after its workers
   *  stopped taking from it — so a task that lands in the queue of a pool shut down meanwhile is
   *  taken back and refused (cancelled by [[DaemonExecutors.dropRejectedAfterShutdown]]), never left
   *  where nothing will run it. */
  case WaitForRoom extends WhenFull((task: Runnable, pool: ThreadPoolExecutor) =>
    if pool.isShutdown then throw new RejectedExecutionException("shut down")
    else {
      pool.getQueue.put(task)
      if pool.isShutdown && pool.getQueue.remove(task) then throw new RejectedExecutionException("shut down")
    })
}

/** An `AbstractExecutorService` whose lifecycle (`shutdown` / `shutdownNow` /
 *  `isShutdown` / `isTerminated` / `awaitTermination`) delegates straight to
 *  `delegate`; subclasses override only `execute`. Shared by the
 *  semaphore-gating and shutdown-tolerant wrappers so the lifecycle plumbing
 *  isn't spelled out twice. */
private[tools] abstract class DelegatingExecutorService(delegate: ExecutorService)
    extends AbstractExecutorService {
  override def shutdown(): Unit                        = delegate.shutdown()
  override def shutdownNow(): java.util.List[Runnable] = delegate.shutdownNow()
  override def isShutdown: Boolean                     = delegate.isShutdown
  override def isTerminated: Boolean                   = delegate.isTerminated
  override def awaitTermination(timeout: Long, unit: TimeUnit): Boolean =
    delegate.awaitTermination(timeout, unit)
}

/** The abstraction the wiring depends on for background-task execution contexts.
 *  Production wires [[SharedExecutionBudget]] (virtual threads under a shared cap);
 *  the determinism harness wires a same-thread implementation so the enrichment
 *  cascade runs by ordering alone, with no thread-pool race to shuffle. */
trait ExecutionBudget {
  def executionContext(name: String): ExecutionContextExecutorService
  def executionContext(name: String, subLimit: Int): ExecutionContextExecutorService

  /** How many background tasks this budget lets run at once; `<= 0` is unbounded.
   *
   *  Exposed so a caller that drives work itself rather than submitting it — the test
   *  harness's synchronous queue drains — can size its own claimants from the SAME
   *  lever, instead of restating a concurrency rule beside the one that already
   *  exists. That matters in both directions: the determinism specs and the
   *  convergence replay passes swap in a same-thread budget to remove every race but
   *  their seeded shuffle, and a drain that pooled regardless would put the race
   *  straight back under the order-independence assertion. */
  def maxConcurrent: Int
}

/**
 * A concurrency budget shared across several execution contexts. Every EC
 * handed out by [[executionContext]] is an independent, separately-shutdownable virtual-
 * thread `ExecutorService`, but they all draw their run permits from ONE
 * shared [[Semaphore]] — so the total number of tasks running at once across
 * *every* EC built from this budget never exceeds `maxConcurrent`.
 *
 * The point is to let unrelated background services (cinema scrape + movie
 * enrichment + the rating refreshers) share a single CPU/concurrency cap on a
 * small box, without merging them into one literal pool. A merged pool would
 * break the ordered cascade-drain shutdown in `Wiring`, which shuts each
 * service's EC independently and relies on each draining before the next; here
 * each service still owns and shuts down its own `ExecutorService`, and only
 * the permit budget is shared.
 *
 * Deadlock note: tasks hold their permit for their whole run, so a task that
 * blocks waiting on *another* task from the SAME budget can deadlock once all
 * permits are held. Every consumer of a shared budget must therefore be
 * fire-and-forget (or block only on a DIFFERENT executor) — which is why the
 * nested-blocking `ParallelDetailFetch` keeps its own pool rather than drawing
 * from the scrape/enrichment budget.
 *
 * `maxConcurrent <= 0` means unbounded — a permit-free passthrough matching
 * `DaemonExecutors.virtualThreadEC` semantics (used by tests that don't want a
 * cap).
 */
final class SharedExecutionBudget(override val maxConcurrent: Int) extends ExecutionBudget {
  private val permits: Option[Semaphore] =
    if maxConcurrent > 0 then Some(new Semaphore(maxConcurrent)) else None

  /** A fresh virtual-thread EC named `${name}-N`, gated by this budget's shared
   *  permits. Shut it down independently of any sibling EC from the same
   *  budget. */
  override def executionContext(name: String): ExecutionContextExecutorService = {
    val underlying = DaemonExecutors.virtualThreadExecutor(name)
    val gated      = permits.fold(underlying)(p => DaemonExecutors.semaphoreGated(underlying, p))
    ExecutionContext.fromExecutorService(DaemonExecutors.dropRejectedAfterShutdown(gated))
  }

  /** Like [[executionContext]], but this EC additionally caps ITS OWN tasks at `subLimit`
   *  running at once — so it shares the budget with its siblings yet never uses
   *  more than `subLimit` of the budget's permits simultaneously. Use for a
   *  lower-priority consumer (e.g. the cinema scrape) that should get only a
   *  slice of the shared budget and never crowd out the rest.
   *
   *  The EC-private sub-permit is acquired BEFORE the shared budget permit, so a
   *  task waiting for a sub-slot doesn't sit holding a budget permit (which would
   *  let `subLimit` parked tasks starve the other consumers). The sub-semaphore
   *  is private to this EC, so there's no cross-consumer deadlock. */
  override def executionContext(name: String, subLimit: Int): ExecutionContextExecutorService = {
    val underlying  = DaemonExecutors.virtualThreadExecutor(name)
    val subGated    = DaemonExecutors.semaphoreGated(underlying, new Semaphore(subLimit.max(1)))
    val budgetGated = permits.fold(subGated)(p => DaemonExecutors.semaphoreGated(subGated, p))
    ExecutionContext.fromExecutorService(DaemonExecutors.dropRejectedAfterShutdown(budgetGated))
  }
}

object SharedExecutionBudget {
  /** The worker's background budget, sized by its resolved `KINOWO_BG_CONCURRENCY`. */
  def forBackground(concurrency: Int): SharedExecutionBudget =
    new SharedExecutionBudget(concurrency)
}
