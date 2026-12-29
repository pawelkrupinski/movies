package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.{ByteArrayOutputStream, PrintStream}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.Promise
import scala.concurrent.duration.DurationInt
import ratchets.testsupport.ThePoint.thePoint
import tools.SpecCleanup.afterwards

class DaemonExecutorsSpec extends AnyFlatSpec with Matchers {

  /** `body` with a latch the pool's tasks wait on; the latch is released and the pool shut down after, whether `body` returns or throws. */
  private def holdingTasksUntilReleased[A](pool: java.util.concurrent.ExecutorService)(body: CountDownLatch => A): A = {
    val release = new CountDownLatch(1)
    afterwards { release.countDown(); pool.shutdownNow() } { body(release) }
  }

  // `Executors.newFixedThreadPool` queued without bound: a producer outrunning the pool grew the
  // queue until the heap was gone. A full bounded pool slows its producer instead.
  "boundedPool" should "run a task on the submitting thread once its queue is full" in {
    val pool    = DaemonExecutors.boundedPool("bounded-pool", threads = 1, queueCapacity = 1, WhenFull.RunOnCaller)
    holdingTasksUntilReleased(pool) { release =>
      pool.execute(() => release.await())          // occupies the one thread
      pool.execute(() => ())                       // fills the queue
      var ranOn: Thread = null
      pool.execute(() => ranOn = Thread.currentThread())
      ranOn shouldBe Thread.currentThread()
    }
  }

  it should "make the submitter wait for room, keeping order, when asked to" in {
    val pool    = DaemonExecutors.singleThreadExecutor("ordered-pool", queueCapacity = 1)
    val order   = new java.util.concurrent.ConcurrentLinkedQueue[Int]()
    holdingTasksUntilReleased(pool) { release =>
      pool.execute(() => { release.await(); order.add(0); () })
      pool.execute(() => { order.add(1); () })
      val third = DedicatedThreads.unstarted(() => pool.execute(() => { order.add(2); () }))
      third.start()
      // The third submit waits for room rather than running on its thread.
      third.join(SpecTimeouts.quiet(200.millis).toMillis)
      third.isAlive shouldBe true
      release.countDown()
      third.join(SpecTimeouts.Io.toMillis)
      thePoint {
        pool.shutdown(); pool.awaitTermination(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
        scala.jdk.CollectionConverters.IterableHasAsScala(order).asScala.toSeq shouldBe Seq(0, 1, 2)
      }
    }
  }

  /** The assertion of the three shut-down-pool cases: a task submitted to the (shut-down) `pool` comes back cancelled, not hanging. */
  private def cancelsASubmission(pool: java.util.concurrent.ExecutorService) = {
    val task = pool.submit(() => 1)
    an[java.util.concurrent.CancellationException] should be thrownBy task.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
  }

  // A submission a shut-down pool will never run used to be DROPPED: `submit(...).get()` and
  // `invokeAll` (the identity prefetch's) then waited on a future no one would ever complete. It
  // is cancelled instead, so whoever waits on it is released at once.
  "a submission to a shut-down pool" should "come back cancelled from a caller-runs pool, not hang its waiter" in {
    val pool = DaemonExecutors.boundedPool("shut-caller-runs", threads = 1, queueCapacity = 1, WhenFull.RunOnCaller)
    pool.shutdown()
    cancelsASubmission(pool)
  }

  it should "come back cancelled from a wait-for-room pool" in {
    val pool = DaemonExecutors.singleThreadExecutor("shut-wait-for-room", queueCapacity = 1)
    pool.shutdown()
    cancelsASubmission(pool)
  }

  it should "come back cancelled from a virtual-thread EC" in {
    val pool = DaemonExecutors.virtualThreadEC("shut-virtual")
    pool.shutdown()
    cancelsASubmission(pool)
  }

  it should "release an invokeAll caller rather than leave it waiting forever" in {
    val pool = DaemonExecutors.boundedPool("shut-invoke-all", threads = 1, queueCapacity = 1, WhenFull.RunOnCaller)
    pool.shutdown()
    val tasks = java.util.List.of[java.util.concurrent.Callable[Int]](() => 1, () => 2)
    val done  = new CountDownLatch(1)
    val caller = DedicatedThreads.unstarted(() => { pool.invokeAll(tasks); done.countDown() })
    caller.setDaemon(true)
    caller.start()
    try done.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true finally caller.interrupt()
  }

  // `shutdownNow` drains the queue and hands the drained tasks back; nothing will ever run them, so a
  // waiter on one of them used to wait forever unless the caller cancelled what it was handed.
  it should "cancel a queued task that shutdownNow drains, whoever called it" in {
    val pool    = DaemonExecutors.singleThreadExecutor("drained-by-shutdown-now", queueCapacity = 1)
    val started = new CountDownLatch(1)
    pool.execute(() => { started.countDown(); try new CountDownLatch(1).await() catch { case _: InterruptedException => () } })
    started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val queued = pool.submit(() => 1)
    pool.shutdownNow()
    thePoint {
      an[java.util.concurrent.CancellationException] should be thrownBy queued.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    }
  }

  // A producer waiting for room got it from `shutdownNow` draining the queue — after the pool had
  // stopped taking from it — and put its task where nothing would ever run it, its future forever
  // incomplete. A task that lands in the queue of a pool shut down meanwhile is taken back, cancelled.
  it should "cancel a task whose producer got room only from the pool shutting down" in {
    val pool    = DaemonExecutors.singleThreadExecutor("stranded-wait-for-room", queueCapacity = 1)
    val release = new CountDownLatch(1)
    pool.execute(() => try release.await() catch { case _: InterruptedException => () })
    pool.execute(() => ())                                       // fills the queue
    val submitted = new java.util.concurrent.atomic.AtomicReference[java.util.concurrent.Future[Int]]()
    val producer  = DedicatedThreads.unstarted(() => submitted.set(pool.submit(() => 1)))
    producer.setDaemon(true)
    producer.start()
    Eventually.eventually(producer.getState shouldBe Thread.State.WAITING, pollMs = 5)
    pool.shutdownNow()
    producer.join(SpecTimeouts.Io.toMillis)
    thePoint {
      an[java.util.concurrent.CancellationException] should be thrownBy submitted.get.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    }
  }

  // A task parked on a permit gate when its executor is shut down NOW is interrupted before it ever
  // ran: its future stayed incomplete, and whoever waited on it waited forever. Cancelled instead —
  // also through two gates, as a sub-limited EC stacks them, where the inner gate holds the outer
  // gate's wrapper. Gates over a pool the spec controls, so the task is seen parked before the stop.
  it should "be cancelled when interrupted while waiting for a permit, through one gate or two" in {
    def parkedThenStopped(gates: Int): java.util.concurrent.Future[Int] = {
      val pool       = java.util.concurrent.Executors.newSingleThreadExecutor()
      val inner      = new java.util.concurrent.Semaphore(0)
      val innerGated = DaemonExecutors.semaphoreGated(pool, inner)
      val gated      = if gates == 1 then innerGated else DaemonExecutors.semaphoreGated(innerGated, new java.util.concurrent.Semaphore(1))
      val parked     = DaemonExecutors.dropRejectedAfterShutdown(gated).submit(() => 1)
      Eventually.eventually(inner.hasQueuedThreads shouldBe true, pollMs = 5)
      pool.shutdownNow()
      parked
    }
    thePoint {
      an[java.util.concurrent.CancellationException] should be thrownBy parkedThenStopped(gates = 1).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      an[java.util.concurrent.CancellationException] should be thrownBy parkedThenStopped(gates = 2).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    }
  }

  // A Scala `Future { }` on a gated EC hands the pool a promise-backed Runnable, not a j.u.c.Future:
  // interrupted on its permit it was never run nor completed, and an `Await` on it hung to its bound.
  it should "fail a Scala Future interrupted while waiting for a permit, not leave it incomplete" in {
    val pool   = java.util.concurrent.Executors.newSingleThreadExecutor()
    val permit = new java.util.concurrent.Semaphore(0)
    val ec     = scala.concurrent.ExecutionContext.fromExecutorService(DaemonExecutors.semaphoreGated(pool, permit))
    val parked = scala.concurrent.Future(1)(using ec)
    Eventually.eventually(permit.hasQueuedThreads shouldBe true, pollMs = 5)
    pool.shutdownNow()
    thePoint {
      an[java.util.concurrent.CancellationException] should be thrownBy scala.concurrent.Await.result(parked, SpecTimeouts.Io)
    }
  }

  // A Scala Future completes on a NonFatal throw only: an interrupt or a fatal error left it incomplete for ever.
  "every pool" should "fail a Scala Future whose body is cut short by an interrupt or a fatal error" in {
    val pools = Seq(
      DaemonExecutors.virtualThreadEC("cut-virtual"),
      DaemonExecutors.boundedEC("cut-gated", 1),
      scala.concurrent.ExecutionContext.fromExecutorService(DaemonExecutors.singleThreadExecutor("cut-single", queueCapacity = 4)))
    afterwards(pools.foreach(_.shutdownNow())) {
      for pool <- pools; cut <- Seq(new InterruptedException("stopped"), new LinkageError("stale class")) do {
        val body = scala.concurrent.Future[Int](throw cut)(using pool)
        intercept[java.util.concurrent.ExecutionException](scala.concurrent.Await.result(body, SpecTimeouts.Io)).getCause shouldBe cut
      }
    }
  }

  "boundedEC" should "cap concurrency for a single EC" in {
    val executionContext = DaemonExecutors.boundedEC("bounded", 3)
    val active           = new java.util.concurrent.atomic.AtomicInteger(0)
    val peak             = new java.util.concurrent.atomic.AtomicInteger(0)
    val started          = new CountDownLatch(3)
    val release          = new CountDownLatch(1)
    val done             = new CountDownLatch(10)
    (0 until 10).foreach(_ => executionContext.execute { () =>
      peak.accumulateAndGet(active.incrementAndGet(), math.max)
      started.countDown()
      release.await()
      active.decrementAndGet()
      done.countDown()
    })
    started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    release.countDown()
    done.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    peak.get shouldBe 3
  }

  // The shutdown race in `Wiring.stop`: a `Future` stage is mid-run on the pool
  // when the pool is shut down; as that stage completes it notifies a terminal
  // callback whose submit lands on the now-shut-down pool. A terminal callback
  // has no downstream promise to absorb the failure into, so the
  // RejectedExecutionException is handed to the EC's failure reporter, which
  // prints a stack trace — one per dangling continuation, the storm in the bug
  // report (in prod the reporter routes through logback, hence the timestamps).
  // `dropRejectedAfterShutdown` (wired into every DaemonExecutors EC) must drop
  // the submit at its source so nothing is ever reported: stderr stays clean.
  "an EC handed out by DaemonExecutors" should "not print a RejectedExecutionException when a Future stage completes after shutdown" in {
    val executionContext      = DaemonExecutors.boundedEC("storm", 1)
    val running = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val worker  = new java.util.concurrent.atomic.AtomicReference[Thread]()
    val printed = captureStdErr {
      val p      = Promise[Int]()
      val stage1 = p.future.map { x => worker.set(Thread.currentThread()); running.countDown(); release.await(); x }(using executionContext)
      stage1.onComplete(_ => ())(using executionContext) // terminal: submit fires from stage1's run(), no
                                           // downstream to capture the failure → it's reported
      p.success(1)                         // schedules stage1 onto executionContext
      running.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      executionContext.shutdown()                        // pool drained while stage1 is still running
      release.countDown()                  // stage1 finishes → notifies the callback → submit rejected
      // The rejected submit happens on stage1's own thread, and an uncaught rejection is
      // reported before that thread ends: once it has ended, anything it would print has.
      worker.get.join(java.time.Duration.ofSeconds(5)) shouldBe true
    }
    thePoint {
      printed should not include "RejectedExecutionException"
    }
  }

  /** Run `body` with `System.err` redirected to a buffer, restore it, and
   *  return everything written. Used to assert the shutdown-race storm no
   *  longer reaches stderr. */
  private def captureStdErr(body: => Any): String = {
    val captured = new ByteArrayOutputStream()
    val original = System.err
    System.setErr(new PrintStream(captured, true))
    try body
    finally System.setErr(original)
    captured.toString
  }

  // ── the edges the mutation run asked for ───────────────────────────────────────────────────────────────────────────

  "cancelUnrun" should "fail a promise with a cancellation naming why, and cancel a future without interrupting it" in {
    val promise = Promise[Int]()
    DaemonExecutors.cancelUnrun(new Runnable { def run(): Unit = () })   // a bare runnable has no waiter
    DaemonExecutors.cancelUnrun(promiseRunnable(promise))
    promise.future.failed.value.flatMap(_.toOption).map(_.getMessage) shouldBe Some("never run: its executor was shut down")
    val interrupts = new java.util.concurrent.atomic.AtomicReference[Option[Boolean]](None)
    val future = new java.util.concurrent.FutureTask[Int](() => 1) {
      override def cancel(mayInterruptIfRunning: Boolean): Boolean = { interrupts.set(Some(mayInterruptIfRunning)); super.cancel(mayInterruptIfRunning) }
    }
    DaemonExecutors.cancelUnrun(future)
    interrupts.get shouldBe Some(false)
  }

  /** A promise as the Runnable a Scala `Future { }` schedules. */
  private def promiseRunnable(promise: Promise[Int]): Runnable =
    new Runnable with scala.concurrent.Promise[Int] {
      def run(): Unit = ()
      export promise.{future, isCompleted, tryComplete}
    }

  "a permit-gated executor" should "never run a task interrupted while it waited for its permit, and cancel it" in {
    val underlying = DaemonExecutors.virtualThreadExecutor("gated-interrupt")
    val gated      = DaemonExecutors.semaphoreGated(underlying, new java.util.concurrent.Semaphore(0))
    val ran        = new java.util.concurrent.atomic.AtomicBoolean(false)
    val task       = gated.submit(() => { ran.set(true); 1 })
    gated.shutdownNow()
    intercept[java.util.concurrent.CancellationException](task.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    gated.awaitTermination(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    ran.get shouldBe false
  }

  it should "run a task once its permit is free, and release the permit" in {
    val permits = new java.util.concurrent.Semaphore(1)
    val gated   = DaemonExecutors.semaphoreGated(DaemonExecutors.virtualThreadExecutor("gated-run"), permits)
    gated.submit(() => 1).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe 1
    // The task's future completes inside its run, and the gate releases the permit after it, in a `finally`: the
    // release is seen once the gated task has ended, not once `get` returns (Order independence #158 read 0 between).
    gated.shutdown()
    gated.awaitTermination(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    permits.availablePermits shouldBe 1
  }

  "the direct executor" should "run a task inline, and report its own shutdown" in {
    val direct = DaemonExecutors.directExecutor()
    var ran    = false
    direct.execute(() => ran = true)
    ran shouldBe true
    direct.isShutdown shouldBe false
    direct.isTerminated shouldBe false
    direct.shutdown()
    direct.isShutdown shouldBe true
    direct.isTerminated shouldBe true
    direct.awaitTermination(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val other = DaemonExecutors.directExecutor()
    other.shutdownNow() shouldBe empty
    other.isShutdown shouldBe true
  }

  "a bounded pool" should "refuse a size or a capacity that is not positive, naming both" in {
    Seq((0, 1), (1, 0), (-1, 1), (1, -1)).foreach { case (threads, capacity) =>
      the[IllegalArgumentException] thrownBy DaemonExecutors.boundedPool("bad", threads, capacity, WhenFull.RunOnCaller) should
        have message s"requirement failed: bad: threads ($threads) and queue capacity ($capacity) must be positive"
    }
    DaemonExecutors.boundedPool("minimal", 1, 1, WhenFull.RunOnCaller).shutdown()
    DaemonExecutors.boundedVirtualPool("minimal-virtual", 1, 1, WhenFull.RunOnCaller).shutdown()
  }

  it should "run its tasks on daemon platform threads named for it, or on virtual threads named for it and a number" in {
    val platform = DaemonExecutors.boundedPool("named-platform", 1, 1, WhenFull.RunOnCaller)
    val virtual  = DaemonExecutors.boundedVirtualPool("named-virtual", 1, 1, WhenFull.RunOnCaller)
    val seen     = (e: java.util.concurrent.ExecutorService) => e.submit(() => { val t = Thread.currentThread(); (t.getName, t.isDaemon, t.isVirtual) }).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    seen(platform) shouldBe (("named-platform", true, false))
    val (virtualName, _, isVirtual) = seen(virtual)
    virtualName shouldBe "named-virtual-0"
    isVirtual shouldBe true
    Seq(platform, virtual).foreach(_.shutdown())
  }

  "a full-queue policy" should "refuse, saying why, once the pool is shut down, and otherwise run or queue the task" in {
    val stopped = new java.util.concurrent.ThreadPoolExecutor(1, 1, 0L, TimeUnit.MILLISECONDS, new java.util.concurrent.LinkedBlockingQueue[Runnable](1))
    stopped.shutdown()
    WhenFull.values.foreach { whenFull =>
      the[java.util.concurrent.RejectedExecutionException] thrownBy whenFull.handler.rejectedExecution(() => (), stopped) should have message "shut down"
    }
    val live = new java.util.concurrent.ThreadPoolExecutor(1, 1, 0L, TimeUnit.MILLISECONDS, new java.util.concurrent.LinkedBlockingQueue[Runnable](1))
    var ran = false
    WhenFull.RunOnCaller.handler.rejectedExecution(() => ran = true, live)
    ran shouldBe true
    val queued = new Runnable { def run(): Unit = () }
    WhenFull.WaitForRoom.handler.rejectedExecution(queued, live)
    live.getQueue.contains(queued) shouldBe true
    live.shutdownNow()
  }

  it should "take back a task queued by a producer that waited for room in a pool shut down meanwhile" in {
    val pool   = new java.util.concurrent.ThreadPoolExecutor(1, 1, 0L, TimeUnit.MILLISECONDS, new java.util.concurrent.LinkedBlockingQueue[Runnable](1))
    val filler = new Runnable { def run(): Unit = () }
    pool.getQueue.put(filler)                                          // full: the next put waits
    val late    = new Runnable { def run(): Unit = () }
    val outcome = new java.util.concurrent.CompletableFuture[Throwable]()
    val waiting = new java.util.concurrent.CountDownLatch(1)
    DedicatedThreads.execute { () =>
      waiting.countDown()
      try { WhenFull.WaitForRoom.handler.rejectedExecution(late, pool); outcome.complete(null) }
      catch { case e: java.util.concurrent.RejectedExecutionException => outcome.complete(e) }
    }
    waiting.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    while pool.getQueue.remainingCapacity() == 1 && !outcome.isDone do Thread.onSpinWait()
    pool.shutdown()
    pool.getQueue.remove(filler)                                       // room: the producer's put lands in a pool already shut down
    val refused = outcome.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    refused.getMessage shouldBe "shut down"
    pool.getQueue.contains(late) shouldBe false
  }

  "a shared budget" should "gate nothing at zero or less, and give a sub-limit of nothing one slot" in {
    Seq(0, -1).foreach { limit =>
      val context = new SharedExecutionBudget(limit).executionContext("unbounded")
      scala.concurrent.Await.result(scala.concurrent.Future(1)(using context), SpecTimeouts.Io) shouldBe 1
      context.shutdown()
    }
    val sub = new SharedExecutionBudget(2).executionContext("sub", 0)
    scala.concurrent.Await.result(scala.concurrent.Future(2)(using sub), SpecTimeouts.Io) shouldBe 2
    sub.shutdown()
    val ungated = new SharedExecutionBudget(0).executionContext("sub-ungated", 0)
    scala.concurrent.Await.result(scala.concurrent.Future(3)(using ungated), SpecTimeouts.Io) shouldBe 3
    ungated.shutdown()
  }
}
