package services.readmodel

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{LogCapture, ManualScheduler, MutableClock, SpecThreadPools}
import tools.ThePoint.thePoint

/** `stop()` waits a bounded time for a tick in flight; one still running when the wait runs out is said, not dropped:
 *  the stop closes the streams anyway by policy, so a WARN. */
class ReadModelUpkeepStopSpec extends AnyFlatSpec with Matchers {

  "ReadModelUpkeep.stop" should "warn when a tick is still running after its bounded wait" in {
    val clock     = new MutableClock(java.time.Instant.EPOCH)
    val scheduler = new ManualScheduler(clock)
    val reader    = TestReadModel.storeRows(Nil)
    val model     = WebReadModel.opened(reader, clock = clock)
    val streams   = new ReadModelStreams(reader, model, ReadModelUpkeep.DefaultReloadInterval, ReadModelUpkeep.DefaultColdRetryInterval,
      ReadModelStreamMetrics.noop, clock)
    val upkeep = new ReadModelUpkeep(model, streams,
      ReadModelUpkeep.Cadence(ReadModelUpkeep.DefaultReloadInterval, ReadModelUpkeep.DefaultColdRetryInterval),
      threadPools = SpecThreadPools.scheduling(scheduler), sleep = _ => ())
    scheduler.neverTerminates()
    val events = LogCapture.thisThread(classOf[ReadModelUpkeep].getName)(upkeep.stop())
    thePoint {
      events.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage).exists(_.contains("still running")) shouldBe true
    }
  }
}
