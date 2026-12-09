package services.tasks

import _root_.tools.DedicatedThreads
import java.util.concurrent.atomic.AtomicLong
import services.tasktypes.TaskType

import tools.SpecTimeouts

import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Millis, Span}



import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration._

class TaskWorkerSpec extends AnyFlatSpec with Matchers with Eventually {
  import TaskType._
  import TaskWorker.PollResult

  private val t0 = Instant.parse("2026-06-07T12:00:00Z")
  // The instant the workers here claim and back off at — an hour after every task is submitted.
  private val specClock = java.time.Clock.fixed(t0.plusSeconds(3600), java.time.ZoneOffset.UTC)

  private class RecordingHandler(val taskType: TaskType, outcome: HandlerOutcome) extends TaskHandler {
    var seen: List[Task] = Nil
    override def handle(task: Task): HandlerOutcome = { seen ::= task; outcome }
  }

  private def worker(q: TaskQueue, hs: Seq[TaskHandler]) =
    TaskWorkers(q, hs, processingTimeout = services.tasks.TaskWorker.ProcessingTimeout(5.minutes), poolSize = settings.WorkerPoolSize(4), clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)

  "claimAndRun" should "claim a waiting task, run its handler, and remove it on Done" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", Map("cinema" -> "x"), submittedAt = t0)
    val h = new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)
    worker(q, Seq(h)).claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    h.seen.map(_.dedupKey) shouldBe List("scrape|x")
    q.countByState() shouldBe empty // completed → removed outright
  }

  it should "remove the task on Skipped just like Done" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Skipped))).claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    q.countByState() shouldBe empty
  }

  it should "ring the doorbell once on a successful claim (baton hand-off) but not on an idle one" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    val w = worker(q, Seq(new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)))
    val before = w.doorbellGeneration
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    w.doorbellGeneration shouldBe before + 1L // baton woke the next worker for the next task
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Idle
    w.doorbellGeneration shouldBe before + 1L // an empty claim must NOT ring
  }

  it should "return a task to waiting on Reschedule" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Reschedule(Some("later"))))).claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  it should "hold a Rescheduled task back from immediate re-claim (per-task backoff)" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Reschedule(Some("later")))))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    // The worker released it with a backoff window (~5s for the first failure),
    // so an immediate re-claim at "now" finds nothing eligible…
    q.claim(WorkerId("w1"), 1.minute, specClock.instant()) shouldBe None
    // …but it's still a Waiting task, claimable once the window has passed.
    q.claim(WorkerId("w1"), 1.minute, specClock.instant().plusSeconds(10)).map(_.dedupKey) shouldBe Some("imdb|x")
  }

  it should "NOT charge an attempt for a Deferred task — it never ran" in {
    // A Reschedule means "this failed"; a Deferred means "this was refused before
    // it started". Charging both alike let a circuit-open host walk its whole
    // backlog up the backoff curve without a single wire call (2026-07-28, Odeon UK).
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Deferred(Some("circuit open")))))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.claim(WorkerId("w1"), 1.minute, specClock.instant().plusSeconds(30)).map(_.attempts) shouldBe Some(1)
  }

  it should "hold a Deferred task until the instant the handler named, not the backoff curve" in {
    // The handler knows when the block lifts (the breaker's own half-open instant),
    // so the task waits exactly that long — no longer, and no shorter.
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val until = specClock.instant().plusSeconds(60)
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Deferred(Some("circuit open"), Some(until)))))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.claim(WorkerId("w1"), 1.minute, until.minusSeconds(1)) shouldBe None                       // still blocked
    q.claim(WorkerId("w1"), 1.minute, until).map(_.dedupKey) shouldBe Some("imdb|x")             // claimable the moment it lifts
  }

  // A host paused by its 429 gate, met by the enrich chain's deferring wait (`HostWait.deferredPast`): every queue task
  // that asks it comes back at the pause's end, its attempt given back, and no pool thread waits the pause out.
  it should "defer every task asking a paused host to the pause's end, parking no thread" in {
    val q      = new InMemoryTaskQueue
    val slept  = new java.util.concurrent.ConcurrentLinkedQueue[Long]()
    val asked  = new AtomicInteger
    val wire   = new tools.HttpFetch {
      def get(url: String): String = { asked.incrementAndGet(); throw new tools.HttpStatusException(429, "GET", url, Some(30.seconds)) }
      def post(url: String, body: String, contentType: String): String = get(url)
    }
    val throttle = new tools.ThrottledHttpFetch(wire, jitterMillis = () => 0, clock = specClock,
      hostWait = tools.HostWait.deferredPast(2.seconds, ms => { slept.add(ms); () }))
    val rating = new TaskHandler {
      val taskType = ImdbRating
      def handle(task: Task): HandlerOutcome = { throttle.get(s"https://api.themoviedb.org/3/movie/${task.dedupKey}"); HandlerOutcome.Done }
    }
    Seq("1", "2").foreach(id => q.enqueue(ImdbRating, id, submittedAt = t0))
    val w = worker(q, Seq(rating))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned      // the 429 pauses the host for 30 s; this task defers to then
    w.claimAndRun(WorkerId("w1")) shouldBe PollResult.Returned      // the next task meets the same pause, unsent
    asked.get shouldBe 1
    slept shouldBe empty
    val pausedUntil = specClock.instant().plusSeconds(30)
    q.claim(WorkerId("w2"), 1.minute, pausedUntil.minusMillis(1)) shouldBe None
    val back = Seq(q.claim(WorkerId("w2"), 1.minute, pausedUntil), q.claim(WorkerId("w3"), 1.minute, pausedUntil)).flatten
    back.map(_.dedupKey).sorted shouldBe Seq("1", "2")
    back.map(_.attempts) shouldBe Seq(1, 1)               // neither deferral was charged an attempt
  }

  it should "hold a Deferred task no longer than the backoff cap, however far off its instant" in {
    // The named instant is a hint: one six hours out (a breaker misconfigured, a bug)
    // would otherwise park the task past every point the pool retries a real failure.
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val farOff = specClock.instant().plusSeconds(6 * 3600)
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Deferred(Some("circuit open"), Some(farOff)))))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.claim(WorkerId("w1"), 1.minute, specClock.instant().plusMillis(TaskWorker.MaxBackoff.toMillis)).map(_.dedupKey) shouldBe Some("imdb|x")
  }

  it should "fall back to the backoff curve when a Deferred names no instant" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Deferred(Some("circuit open"), None))))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.claim(WorkerId("w1"), 1.minute, specClock.instant()) shouldBe None                                              // an unhinted defer still can't hot-loop
    q.claim(WorkerId("w1"), 1.minute, specClock.instant().plusSeconds(10)).map(_.dedupKey) shouldBe Some("imdb|x")
  }

  // Prod PL 2026-10-04: a pod replaced at 22:08 left three tasks worked-on until their 5-minute lease ran out.
  "a stopping worker" should "hand an in-flight task back as its handler returns to the stop: claimable at once, no attempt charged" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "rating|x", submittedAt = t0)
    val running = new java.util.concurrent.CountDownLatch(1)
    val fetching = new TaskHandler {
      val taskType: TaskType = ImdbRating
      def handle(task: Task): HandlerOutcome = {
        running.countDown()
        new java.util.concurrent.CountDownLatch(1).await()   // an in-flight fetch: only the stop's interrupt ends it
        HandlerOutcome.Done
      }
    }
    val w = TaskWorkers(q, Seq(fetching), poolSize = settings.WorkerPoolSize(1), clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.start()
    running.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    w.stop()
    q.countByState() shouldBe Map(TaskState.Waiting -> 1L)
    q.claim(WorkerId("next-pod"), 5.minutes, specClock.instant()).map(t => (t.dedupKey, t.attempts)) shouldBe Some(("rating|x", 1))
  }

  it should "hand back a task whose handler outlives the grace, and keep it handed back when that handler finishes late" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "rating|y", submittedAt = t0)
    val (running, finish) = (new java.util.concurrent.CountDownLatch(1), new java.util.concurrent.CountDownLatch(1))
    val stubborn = new TaskHandler {
      val taskType: TaskType = ImdbRating
      def handle(task: Task): HandlerOutcome = {
        running.countDown()
        var done = false
        while (!done) try { done = finish.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) || true }
                      catch { case _: InterruptedException => () }   // ignores the interrupt
        HandlerOutcome.Done
      }
    }
    val w = TaskWorkers(q, Seq(stubborn), poolSize = settings.WorkerPoolSize(1), stopGrace = 50.millis, clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.start()
    running.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    w.stop()
    q.countByState() shouldBe Map(TaskState.Waiting -> 1L)            // handed back by the stop itself
    finish.countDown()                                                // the handler finishes late…
    eventually(timeout(Span(SpecTimeouts.Io.toMillis, Millis))) {
      q.claim(WorkerId("next-pod"), 5.minutes, specClock.instant()).map(_.dedupKey) shouldBe Some("rating|y")   // …and its Done took nothing
    }
  }

  "TaskWorker.untilClaimable" should "never ring before the hold ends, however the hold splits a millisecond" in {
    // Cut to whole milliseconds, a hold ending at 500.95 ms rang at 500 ms: the claim found nothing yet,
    // and the pool parked again for the whole idle backstop. Linux CI timers fire that early; macOS's don't.
    val until = t0.plusMillis(500).plusNanos(950000)
    TaskWorker.untilClaimable(t0, Some(until)).map(_.toNanos) shouldBe Some(500950000L)
    TaskWorker.untilClaimable(t0, Some(t0))                  shouldBe None // already claimable: ring now
    TaskWorker.untilClaimable(t0, Some(t0.minusSeconds(1)))  shouldBe None
    TaskWorker.untilClaimable(t0, None)                      shouldBe None
  }

  "TaskWorker.retryBackoffFor" should "ramp exponentially from 5s and cap at 30 minutes" in {
    TaskWorker.retryBackoffFor(1)   shouldBe 5.seconds
    TaskWorker.retryBackoffFor(2)   shouldBe 10.seconds
    TaskWorker.retryBackoffFor(3)   shouldBe 20.seconds
    TaskWorker.retryBackoffFor(10)  shouldBe 30.minutes  // capped
    TaskWorker.retryBackoffFor(100) shouldBe 30.minutes  // stays capped, no shift overflow
  }

  // A task that failed every time used to be retried FOREVER: the backoff caps at 30
  // minutes, but nothing ever gave up, so a permanently-broken task rode the queue for
  // the life of the deployment. Past `maxAttempts` it is dropped and metered as
  // `exhausted`; a reaper that still finds the work due re-creates it fresh.
  private def exhaustedBy(handler: TaskHandler): (InMemoryTaskQueue, Seq[String], PollResult) = {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    // Walk the task to one attempt short of the cap with bare claim/release cycles.
    (1 until 3).foreach { _ => val t = q.claim(WorkerId("w9"), 1.minute, t0).get; q.release(t.id, WorkerId("w9")) }
    val outcomes = scala.collection.mutable.Buffer.empty[String]
    val observer = new TaskObserver {
      def onStarted(task: Task): Unit = ()
      def onFinished(task: Task, outcome: String, handleMillis: Long): Unit = outcomes += outcome
    }
    val w = TaskWorkers(q, Seq(handler), maxAttempts = services.tasks.TaskWorker.MaxAttempts(3), observer = observer, clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    val result = w.claimAndRun(WorkerId("w0"))
    (q, outcomes.toSeq, result)
  }

  // The reaper re-asked an exhausted rating key on its very next tick — two Akademia Polskiego Filmu event titles
  // went through their 12 attempts about 500 times each (2026-11-23..12-06) — because nothing told it the queue
  // had given the question up. The drop hook does; the chain hook stays a success's.
  it should "tell the drop hook, not the chain hook, of a task it exhausted or failed permanently" in {
    def hooked(answer: Task => HandlerOutcome, attemptsBefore: Int): (Seq[String], Seq[String]) = {
      val q = new InMemoryTaskQueue
      q.enqueue(ImdbRating, "imdb|x", Map("title" -> "Film"), submittedAt = t0)
      (0 until attemptsBefore).foreach { _ => val t = q.claim(WorkerId("w9"), 1.minute, t0).get; q.release(t.id, WorkerId("w9")) }
      val dropped, chained = scala.collection.mutable.Buffer.empty[String]
      val handler = new TaskHandler { val taskType = ImdbRating; def handle(task: Task) = answer(task) }
      TaskWorkers(q, Seq(handler), maxAttempts = services.tasks.TaskWorker.MaxAttempts(3),
        onCompleted = chained += _.dedupKey, onDropped = dropped += _.dedupKey,
        clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
        .claimAndRun(WorkerId("w0"))
      (dropped.toSeq, chained.toSeq)
    }
    hooked(_ => throw new RuntimeException("HTTP 400"), attemptsBefore = 2) shouldBe (Seq("imdb|x"), Nil)
    hooked(_ => throw new IllegalArgumentException("requirement failed"), attemptsBefore = 0) shouldBe (Seq("imdb|x"), Nil)
    hooked(_ => HandlerOutcome.Done, attemptsBefore = 2) shouldBe (Nil, Seq("imdb|x"))
    hooked(_ => throw new RuntimeException("HTTP 503"), attemptsBefore = 0) shouldBe (Nil, Nil)   // retried, neither
  }

  it should "drop a task that has exhausted its attempts on Reschedule instead of retrying again" in {
    val (q, outcomes, result) = exhaustedBy(new RecordingHandler(ImdbRating, HandlerOutcome.Reschedule(Some("still broken"))))
    result shouldBe PollResult.Completed
    q.countByState() shouldBe empty                      // gone — not waiting for a 13th try
    outcomes shouldBe Seq(WorkerTaskMetrics.Outcome.Exhausted)
  }

  // The log-level rule (CLAUDE.md, "Log levels"): the failed attempt that will be tried again is a WARN, the give-up an ERROR.
  it should "log the attempt it will retry at WARN and the drop of an exhausted task at ERROR" in {
    val handler = new TaskHandler {
      val taskType = ImdbRating
      def handle(task: Task): HandlerOutcome = throw new RuntimeException("HTTP 503")
    }
    val levelsOf = (attemptsBefore: Int) => _root_.tools.LogCapture.thisThread(classOf[TaskSettlement].getName) {
      val q = new InMemoryTaskQueue
      q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
      (1 until attemptsBefore).foreach { _ => val t = q.claim(WorkerId("w9"), 1.minute, t0).get; q.release(t.id, WorkerId("w9")) }
      val w = TaskWorkers(q, Seq(handler), maxAttempts = services.tasks.TaskWorker.MaxAttempts(3), clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
      val _ = w.claimAndRun(WorkerId("w0"))
    }.map(_.getLevel)
    levelsOf(1) shouldBe Seq(ch.qos.logback.classic.Level.WARN)
    levelsOf(3) shouldBe Seq(ch.qos.logback.classic.Level.WARN, ch.qos.logback.classic.Level.ERROR)
  }

  it should "drop a task that has exhausted its attempts when the handler throws" in {
    val (q, outcomes, _) = exhaustedBy(new TaskHandler {
      val taskType = ImdbRating
      def handle(task: Task) = throw new RuntimeException("kaboom")
    })
    q.countByState() shouldBe empty
    outcomes shouldBe Seq(WorkerTaskMetrics.Outcome.Exhausted)
  }

  it should "keep rescheduling below the attempt cap" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val t = q.claim(WorkerId("w9"), 1.minute, t0).get; q.release(t.id, WorkerId("w9"))   // attempts = 1, cap is 3
    val w = TaskWorkers(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Reschedule(Some("later")))), maxAttempts = services.tasks.TaskWorker.MaxAttempts(3), clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned                  // attempt 2 of 3 — still retried
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  it should "return a task to waiting when the handler throws" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val boom = new TaskHandler {
      val taskType = ImdbRating
      def handle(task: Task) = throw new RuntimeException("kaboom")
    }
    worker(q, Seq(boom)).claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  // ES 2026-09-21: `rekey requires same normalised cleanTitle` threw on each of 12
  // attempts over 1h45m. A violated `require` is a bug in the inputs, not an outage, so
  // a retry can only replay it: fail the task once, metered apart from `exhausted`.
  private def firstAttemptThrowing(e: Throwable): (InMemoryTaskQueue, Seq[String], PollResult) = {
    val q = new InMemoryTaskQueue
    q.enqueue(ResolveImdbId, "resolve-imdbid|La luz|2026", submittedAt = t0)
    val outcomes = scala.collection.mutable.Buffer.empty[String]
    val observer = new TaskObserver {
      def onStarted(task: Task): Unit = ()
      def onFinished(task: Task, outcome: String, handleMillis: Long): Unit = outcomes += outcome
    }
    val throwing = new TaskHandler { val taskType = ResolveImdbId; def handle(task: Task) = throw e }
    val result = TaskWorkers(q, Seq(throwing), maxAttempts = services.tasks.TaskWorker.MaxAttempts(12), observer = observer, clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen).claimAndRun(WorkerId("w0"))
    (q, outcomes.toSeq, result)
  }

  it should "drop a task on its first violated requirement instead of retrying it to exhaustion" in {
    val (q, outcomes, result) = firstAttemptThrowing(new IllegalArgumentException(
      "requirement failed: rekey requires same normalised cleanTitle: La luz que imaginamos vs La luz que imaginamos"))
    result shouldBe PollResult.Completed
    q.countByState() shouldBe empty
    outcomes shouldBe Seq(WorkerTaskMetrics.Outcome.Permanent)
  }

  it should "still retry an IllegalArgumentException subclass parsed out of an upstream payload" in {
    // `NumberFormatException` is an IllegalArgumentException, but it comes from reading a
    // response — a truncated or error page is transient, so it keeps the retry curve.
    val (q, outcomes, result) = firstAttemptThrowing(new NumberFormatException("For input string: \"<html>\""))
    result shouldBe PollResult.Returned
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
    outcomes shouldBe Seq(WorkerTaskMetrics.Outcome.Failed)
  }

  // Regression: `stop()` interrupts every worker to break an in-flight fetch/sleep. When
  // the interrupt lands while a handler is blocked in an HTTP fetch (RealHttpFetch.send →
  // CompletableFuture.get), it surfaces as an InterruptedException — which `NonFatal`
  // (and so the `Try` wrappers in claimAndRun/runHandler) treats as FATAL and rethrows.
  // It then escaped the worker thread's run method uncaught and was reported to Sentry as
  // a FATAL InterruptedException on EVERY worker restart (mechanism UncaughtExceptionHandler,
  // 133+ occurrences) — pure shutdown noise. `tick` now swallows it as the stop signal, so
  // the loop's `while (running.get())` ends the thread cleanly. Fails before the fix
  // (`tick` rethrows the InterruptedException), passes after.
  it should "swallow a handler's InterruptedException (stop interrupt) instead of escaping the worker thread" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|x", submittedAt = t0)
    val interrupted = new TaskHandler {
      val taskType = ImdbRating
      def handle(task: Task) = throw new InterruptedException("interrupted mid-fetch")
    }
    noException should be thrownBy worker(q, Seq(interrupted)).tick(WorkerId("w0"))
  }

  // A queue that cannot answer (Mongo down mid-claim, or a settle's write failing after the handler ran — the task
  // then stays leased until the reaper takes it back) parked the worker as if the queue were empty, and nothing said
  // so: a pool doing no work at all logged nothing.
  it should "log a queue failure a tick swallows, instead of parking silently as if nothing were waiting" in {
    val unreachable = new ForwardingTaskQueue(new InMemoryTaskQueue) {
      override def claim(workerId: WorkerId, lease: FiniteDuration, now: Instant): Option[Task] =
        throw new IllegalStateException("queue unreachable")
    }
    // A one-millisecond backstop on a stopwatch whose every reading is a second past the last: the idle park that
    // follows the failure ends after its first wait.
    val ticking = { val seconds = new AtomicInteger(0); new tools.Stopwatch(() => seconds.incrementAndGet() * 1000000000L) }
    val pool    = TaskWorkers(unreachable, Seq.empty, idleBackstop = TaskWorker.IdleBackstop(1.milli), clock = specClock,
                              threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = ticking)
    val lines   = tools.LogCapture.capture(classOf[TaskWorker].getName)(pool.tick(WorkerId("w0"))).map(_.getFormattedMessage)
    lines.exists(_.contains("queue unreachable")) shouldBe true
  }

  it should "return a task to waiting when no handler is registered for its type" in {
    val q = new InMemoryTaskQueue
    q.enqueue(McRating, "mc|x", submittedAt = t0)
    worker(q, Seq.empty).claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  // Read once (CLAUDE.md): a task's settlement reads the clock once, handled or not: the two answers of a clock moving a
  // day on every read would put the retry a day away from the backoff it is decided on.
  it should "read the clock once settling a task, whether a handler ran it or none is wired" in {
    for (handlers <- Seq(Seq(new RecordingHandler(McRating, HandlerOutcome.Reschedule(Some("later")))), Seq.empty)) {
      val moving = new tools.MutableClock(t0).movingEachReadBy(java.time.Duration.ofDays(1))
      val q      = new InMemoryTaskQueue
      q.enqueue(McRating, "mc|x", submittedAt = t0)
      val dispatch = new TaskDispatch(handlers, new TaskSettlement(q, clock = moving), tools.SpecStopwatch.Frozen)
      val task   = q.claim(WorkerId("w0"), 5.minutes, t0).get
      val before = moving.readCount
      dispatch.run(task, WorkerId("w0"), stopping = false) shouldBe PollResult.Returned
      moving.readCount - before shouldBe 1
    }
  }

  // A queued task nothing here handles (a type whose handler was deleted, or one wired only in
  // another country) used to go back claimable at once: as the oldest row it was the next claim
  // again, every claim, and starved the tasks queued behind it (PL's leftover ResolveImdbId, 22,570
  // claims overnight). Handed back held off, the tasks behind it run.
  it should "hold a task with no handler back, so the tasks queued behind it are claimed" in {
    val q = new InMemoryTaskQueue
    q.enqueue(McRating, "mc|x", submittedAt = t0)
    q.enqueue(ImdbRating, "imdb|y", submittedAt = t0.plusSeconds(1))
    val w = worker(q, Seq(new RecordingHandler(ImdbRating, HandlerOutcome.Done)))
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Returned
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Idle
  }

  it should "be idle when the queue is empty" in {
    worker(new InMemoryTaskQueue, Seq.empty).claimAndRun(WorkerId("w0")) shouldBe PollResult.Idle
  }

  it should "claim only one task per call, so the pool processes one at a time per worker" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    q.enqueue(ImdbRating, "imdb|y", submittedAt = t0.plusSeconds(1))
    val scrape = new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)
    val imdb   = new RecordingHandler(ImdbRating, HandlerOutcome.Done)
    val w      = worker(q, Seq(scrape, imdb))

    // First call takes exactly one task (the oldest); the second is still waiting.
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
    q.countByState().getOrElse(TaskState.WorkedOn, 0L) shouldBe 0L // first task removed, not lingering

    // A second call drains the rest; each task routed to its own handler.
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    w.claimAndRun(WorkerId("w0")) shouldBe PollResult.Idle
    scrape.seen.map(_.dedupKey) shouldBe List("scrape|x")
    imdb.seen.map(_.dedupKey) shouldBe List("imdb|y")
    q.countByState() shouldBe empty // both completed → removed
  }

  it should "let two workers each hold one of two waiting tasks at once" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    q.enqueue(ScrapeCinema, "scrape|y", submittedAt = t0.plusSeconds(1))
    // Two distinct worker ids claim concurrently; the second can't steal the
    // first's leased task, so each ends up on a different one.
    val a = q.claim(WorkerId("w0"), 5.minutes, t0).get
    val b = q.claim(WorkerId("w1"), 5.minutes, t0).get
    Set(a.dedupKey, b.dedupKey) shouldBe Set("scrape|x", "scrape|y")
    q.countByState().getOrElse(TaskState.WorkedOn, 0L) shouldBe 2L
  }

  it should "time out a task stuck in processing past the timeout and reprocess it" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    // A worker claims it then "crashes": never completes, lease expires in 1ms.
    q.claim(WorkerId("crashed-worker"), 1.minute, now = t0).get
    q.countByState().getOrElse(TaskState.WorkedOn, 0L) shouldBe 1L
    q.reapExpiredLeases(now = t0.plusSeconds(59)) shouldBe 0 // still leased

    q.reapExpiredLeases(now = t0.plusSeconds(61)) shouldBe 1 // reaped back to waiting (the shared reaper's job)
    val h = new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)
    worker(q, Seq(h)).claimAndRun(WorkerId("w0")) shouldBe PollResult.Completed
    h.seen.map(_.dedupKey) shouldBe List("scrape|x")
    q.countByState() shouldBe empty // completed → removed
  }

  "InMemoryTaskQueue.watchWaiting" should "ring on a fresh enqueue, not on a duplicate, and stop after close" in {
    val q     = new InMemoryTaskQueue
    val rings = new AtomicInteger(0)
    val holds  = new java.util.concurrent.CopyOnWriteArrayList[Option[Instant]]()
    val handle = q.watchWaiting { hold => rings.incrementAndGet(); holds.add(hold); () }.get

    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Added
    rings.get() shouldBe 1
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Duplicate
    rings.get() shouldBe 1 // a no-op duplicate must not ring

    q.enqueue(ScrapeCinema, "scrape|held", submittedAt = t0, notBefore = Some(t0.plusSeconds(90))) shouldBe EnqueueResult.Added
    scala.jdk.CollectionConverters.ListHasAsScala(holds).asScala.toList shouldBe List(None, Some(t0.plusSeconds(90))) // a held task's ring carries its hold

    handle.close()
    q.enqueue(ImdbRating, "imdb|y", submittedAt = t0) shouldBe EnqueueResult.Added
    rings.get() shouldBe 2 // unsubscribed — no more rings
  }

  "TaskDoorbell" should "return at once when a ring already moved the generation past the snapshot (no lost wakeup)" in {
    val d     = new TaskDoorbell(tools.SpecStopwatch.Frozen)
    val since = d.generation
    d.ring() // ring lands in the gap between snapshot and park
    val started = System.nanoTime()
    d.awaitSince(since, 60000L) // must NOT block on the 60s timeout
    ((System.nanoTime() - started) / 1000000L) should be < 1000L
  }

  it should "wake a parked waiter when rung" in {
    val d     = new TaskDoorbell(tools.SpecStopwatch.Frozen)
    val since = d.generation
    val wokeAt = new AtomicLong(0L)
    val parked = DedicatedThreads.unstarted(() => { d.awaitSince(since, 60000L); wokeAt.set(System.nanoTime()) })
    parked.start()
    eventually(timeout(SpecTimeouts.Settle), interval(Span(5, Millis))) {
      parked.getState shouldBe Thread.State.TIMED_WAITING // parked on the doorbell
    }
    val rungAt = System.nanoTime()
    d.ring()
    parked.join(SpecTimeouts.Io.toMillis)
    parked.isAlive shouldBe false
    ((wokeAt.get - rungAt) / 1000000L) should be < 1000L
  }

  it should "time out and return when no ring arrives" in {
    // A stopwatch 40 ms further on at each reading: the 80 ms deadline is past on the third.
    val readings = new java.util.concurrent.atomic.AtomicLong(0L)
    val d       = new TaskDoorbell(new tools.Stopwatch(() => readings.getAndAdd(40L * 1000000L)))
    val started = System.nanoTime()
    d.awaitSince(d.generation, 80L)
    val elapsed = (System.nanoTime() - started) / 1000000L
    elapsed should be >= 60L  // waited ~the timeout (allow scheduler slack)
    elapsed should be < 2000L // but it did return
  }

  it should "read its deadline on the stopwatch it is handed" in {
    // This stopwatch stands still for its first three readings, then leaps a minute: the doorbell waits its 100 ms
    // timeout again until the stopwatch says the deadline is past, three waits in all, whatever the real clock says.
    val readings = new java.util.concurrent.atomic.AtomicInteger(0)
    val d        = new TaskDoorbell(new tools.Stopwatch(() => if (readings.incrementAndGet() <= 3) 0L else 60000L * 1000000L))
    val started  = System.nanoTime()
    d.awaitSince(d.generation, 100L)
    readings.get() shouldBe 4                                              // the deadline, then a look after each wait
    ((System.nanoTime() - started) / 1000000L) should be >= 250L
  }

  "a running pool" should "pick up a task pushed after start via the doorbell, without waiting out the idle backstop" in {
    val emptyClaims = new AtomicInteger(0)
    val q = new InMemoryTaskQueue {
      override def claim(workerId: WorkerId, lease: FiniteDuration, now: Instant): Option[Task] = {
        val claimed = super.claim(workerId, lease, now)
        if (claimed.isEmpty) emptyClaims.incrementAndGet()
        claimed
      }
    }
    val h = new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)
    // idleBackstop a full minute: the ONLY way this task runs inside the
    // assertion window is the watchWaiting doorbell ringing the parked worker.
    val w = TaskWorkers(q, Seq(h), processingTimeout = services.tasks.TaskWorker.ProcessingTimeout(5.minutes),
      retryBackoff = services.tasks.TaskWorker.RetryBackoff(1.second), idleBackstop = services.tasks.TaskWorker.IdleBackstop(1.minute), poolSize = settings.WorkerPoolSize(1), clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.start()
    try {
      // The lone worker found nothing and is parking: it read the doorbell's generation BEFORE that
      // claim, so the enqueue's ring wakes it however the park and the ring interleave.
      eventually(timeout(SpecTimeouts.Settle), interval(Span(5, Millis)))(emptyClaims.get should be >= 1)
      q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
      eventually(timeout(SpecTimeouts.Settle), interval(Span(20, Millis))) {
        q.countByState() shouldBe empty // picked up + completed (removed) via the doorbell
      }
      h.seen.map(_.dedupKey) shouldBe List("scrape|x")
    } finally w.stop()
  }

  // The root's stop shuts the loops' pool (registered as start() builds it, so closed BEFORE the worker's own stop, newest
  // first) while `running` is still set: each loop took the interrupt for a spurious one and parked again, so the pool
  // never ended, ate the root's whole stop grace, and left every pool closed after it no time at all (Main #3199,
  // WorkerWiringLifecycleSpec: five pools unterminated).
  it should "end its loops when the root shuts their pool before stopping the worker" in {
    val emptyClaims = new AtomicInteger(0)
    val q = new InMemoryTaskQueue {
      override def claim(workerId: WorkerId, lease: FiniteDuration, now: Instant): Option[Task] = {
        val claimed = super.claim(workerId, lease, now)
        if (claimed.isEmpty) emptyClaims.incrementAndGet()
        claimed
      }
    }
    val resources = new tools.ManagedResources(tools.SpecStopwatch.Frozen)
    val w = TaskWorkers(q, Seq.empty, idleBackstop = services.tasks.TaskWorker.IdleBackstop(1.minute),
      poolSize = settings.WorkerPoolSize(2), clock = specClock, threadPools = tools.ThreadPools.managedBy(resources),
      sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.start()
    try {
      eventually(timeout(SpecTimeouts.Settle), interval(Span(5, Millis)))(emptyClaims.get should be >= 2) // both parked
      resources.closeAll()
      resources.unterminated shouldBe empty // before: the pool still parked, past the whole grace
    } finally w.stop()
  }

  it should "pick up a task enqueued on hold the moment its hold ends, without waiting out the idle backstop" in {
    // A staggered ScrapeChunk fan-out is inserted at once, each chunk held by `notBefore`. Its insert
    // rang when nothing was claimable yet, and a hold ending writes nothing — so the pool, parked
    // again, sat out the 30 s backstop: worker-uk's oldest claimable chunk read 0–28 s all night
    // with three of four slots idle (2026-10-07).
    // The hold has to end in real time, on the clock the worker claims by: t0, moving with elapsed time.
    val started = System.nanoTime()
    val clock = new java.time.Clock {
      override def instant(): Instant                          = t0.plusNanos(System.nanoTime() - started)
      override def getZone: java.time.ZoneId                   = java.time.ZoneOffset.UTC
      override def withZone(zone: java.time.ZoneId): java.time.Clock = this
    }
    val emptyClaims = new AtomicInteger(0)
    val q = new InMemoryTaskQueue {
      override def claim(workerId: WorkerId, lease: FiniteDuration, now: Instant): Option[Task] = {
        val claimed = super.claim(workerId, lease, now)
        if (claimed.isEmpty) emptyClaims.incrementAndGet()
        claimed
      }
    }
    val claimedAt = new java.util.concurrent.atomic.AtomicReference[Instant]()
    val h = new RecordingHandler(ScrapeCinema, HandlerOutcome.Done) {
      override def handle(task: Task): HandlerOutcome = { claimedAt.set(clock.instant()); super.handle(task) }
    }
    val w = TaskWorkers(q, Seq(h), processingTimeout = services.tasks.TaskWorker.ProcessingTimeout(5.minutes),
      retryBackoff = services.tasks.TaskWorker.RetryBackoff(1.second), idleBackstop = services.tasks.TaskWorker.IdleBackstop(10.minutes),
      poolSize = settings.WorkerPoolSize(1), clock = clock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen)
    w.start()
    try {
      eventually(timeout(SpecTimeouts.Settle), interval(Span(5, Millis)))(emptyClaims.get should be >= 1)
      // A hold that ends between two milliseconds: a wait cut to whole milliseconds rings before it ends.
      val heldUntil = clock.instant().plusMillis(500).plusNanos(950000)
      q.enqueue(ScrapeCinema, "scrape|held", submittedAt = clock.instant(), notBefore = Some(heldUntil))
      eventually(timeout(SpecTimeouts.Settle), interval(Span(20, Millis))) {
        q.countByState() shouldBe empty
      }
      h.seen.map(_.dedupKey) shouldBe List("scrape|held")
      claimedAt.get.isBefore(heldUntil) shouldBe false // not claimed before its hold ended
    } finally w.stop()
  }

  "the TaskObserver" should "report a claim, then the mapped outcome for every handler result" in {
    
    import WorkerTaskMetrics.Outcome

    class RecordingObserver extends TaskObserver {
      var started:  List[String]            = Nil
      var finished: List[(String, String)]  = Nil
      def onStarted(task: Task): Unit                                       = started ::= task.taskType.name
      def onFinished(task: Task, outcome: String, handleMillis: Long): Unit = finished ::= (task.taskType.name -> outcome)
    }

    def observed(handlers: Seq[TaskHandler]): (List[String], List[(String, String)]) = {
      val q = new InMemoryTaskQueue
      q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
      val obs = new RecordingObserver
      TaskWorkers(q, handlers, processingTimeout = services.tasks.TaskWorker.ProcessingTimeout(5.minutes), poolSize = settings.WorkerPoolSize(4), observer = obs, clock = specClock, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking, stopwatch = tools.SpecStopwatch.Frozen).claimAndRun(WorkerId("w0"))
      (obs.started, obs.finished)
    }
    val throwing = new TaskHandler { val taskType = ScrapeCinema; def handle(task: Task): HandlerOutcome = throw new RuntimeException("boom") }

    observed(Seq(new RecordingHandler(ScrapeCinema, HandlerOutcome.Done)))         shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.Done))
    observed(Seq(new RecordingHandler(ScrapeCinema, HandlerOutcome.Skipped)))      shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.Skipped))
    observed(Seq(new RecordingHandler(ScrapeCinema, HandlerOutcome.Reschedule()))) shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.Rescheduled))
    observed(Seq(new RecordingHandler(ScrapeCinema, HandlerOutcome.Deferred())))   shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.Deferred))
    observed(Seq(throwing))                                                        shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.Failed))
    observed(Seq.empty)                                                            shouldBe (List("ScrapeCinema"), List("ScrapeCinema" -> Outcome.NoHandler))
  }
}
