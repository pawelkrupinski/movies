package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class WorkerHeartbeatSpec extends AnyFlatSpec with Matchers {

  "WorkerHeartbeat" should "seed its liveness pulse at construction time" in {
    val hb = new WorkerHeartbeat(new InMemoryTaskQueue, now = () => 1000L, threadPools = tools.ThreadPools.Unmanaged)
    hb.lastTickMillis shouldBe 1000L
  }

  it should "advance the liveness pulse on every beat" in {
    var clock = 1000L
    val hb = new WorkerHeartbeat(new InMemoryTaskQueue, now = () => clock, threadPools = tools.ThreadPools.Unmanaged)
    hb.lastTickMillis shouldBe 1000L
    clock = 61_000L
    hb.beat()
    hb.lastTickMillis shouldBe 61_000L
  }

  it should "stamp the pulse even if the queue read fails (the pulse proves the THREAD ran, not Mongo)" in {
    var clock = 1000L
    val hb = new WorkerHeartbeat(new FailingReadTaskQueue(new RuntimeException("Mongo down")), now = () => clock, threadPools = tools.ThreadPools.Unmanaged)
    clock = 61_000L
    noException should be thrownBy hb.beat()
    hb.lastTickMillis shouldBe 61_000L       // …the pulse still advanced
  }

  it should "log an unreadable queue as UNKNOWN, never as an empty one" in {
    val queue = new FailingReadTaskQueue(new RuntimeException("Mongo down"))
    val line  = new WorkerHeartbeat(queue, now = () => 1000L, threadPools = tools.ThreadPools.Unmanaged).statusLine(scala.util.Try(queue.countByState()))
    line should include ("UNKNOWN")
    line should include ("Mongo down")
    line should not include ("waiting=0")
  }

  // The UNKNOWN line used to be logged at INFO like every healthy beat: a failed read said at the level of a routine one.
  it should "log an unreadable queue at WARN, a readable one at INFO" in {
    def levels(queue: TaskQueueMonitor) = tools.LogCapture.thisThread(classOf[WorkerHeartbeat].getName) {
      val _ = new WorkerHeartbeat(queue, now = () => 1000L, threadPools = tools.ThreadPools.Unmanaged).beat() // only what it logs
    }.filter(_.getFormattedMessage.startsWith("worker heartbeat")).map(_.getLevel)
    val unreadable = levels(new FailingReadTaskQueue(new RuntimeException("Mongo down")))
    val readable   = levels(new InMemoryTaskQueue)
    thePoint {
      unreadable shouldBe Seq(ch.qos.logback.classic.Level.WARN)
      readable shouldBe Seq(ch.qos.logback.classic.Level.INFO)
    }
  }

  // A beat that could not read the queue logged UNKNOWN and still completed worker-heartbeat's tick, so a queue
  // unreadable for hours never went stale.
  it should "not complete its tick when the queue depth could not be read" in {
    val failing = new FailingReadTaskQueue(new RuntimeException("Mongo down"))
    val ticks   = new tools.RecordingTickRecorder
    def beat(hb: WorkerHeartbeat): Unit =
      tools.ScheduledTick.recorded("worker-heartbeat", scala.concurrent.duration.Duration(60, "seconds"), play.api.Logger(getClass), ticks)(hb.beat())
    beat(new WorkerHeartbeat(failing, now = () => 1000L, threadPools = tools.ThreadPools.Unmanaged))
    ticks.completedRuns shouldBe empty
    beat(new WorkerHeartbeat(new InMemoryTaskQueue, now = () => 1000L, threadPools = tools.ThreadPools.Unmanaged))
    ticks.completedRuns should have size 1
  }
}
