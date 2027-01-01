package modules

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Mode

/** /debug is a Dev-only corpus inspector: in Dev the wiring starts a snapshot warm-up ticker and reads the debug
 *  stacks; in every other mode it starts none. The ticker is registered with [[tools.ManagedResources]], so `stop()`
 *  shuts it (a dev reload must not leave the previous app's ticker reading). */
class DebugWiringDevModeSpec extends AnyFlatSpec with Matchers {

  private class ModeWiring(mode: Mode) extends TestWebWiring() {
    override def environmentMode: Mode = mode
    // Dev refuses a missing Mongo unless told it is optional.
    override lazy val env: tools.Env = tools.Env.of("MONGODB_OPTIONAL" -> "true")
    def ticker: Option[java.util.concurrent.ScheduledExecutorService] = debugSnapshotTicker
  }

  "A Dev wiring" should "start the /debug snapshot ticker and shut it on stop" in {
    val wiring = new ModeWiring(Mode.Dev)
    wiring.boot()
    val ticker = wiring.ticker.get
    ticker.isShutdown shouldBe false
    wiring.shutdown()
    ticker.isShutdown shouldBe true
  }

  "A Test wiring" should "start no /debug snapshot ticker" in {
    val wiring = new ModeWiring(Mode.Test)
    try {
      wiring.boot()
      wiring.ticker shouldBe None
    } finally wiring.shutdown()
  }
}
