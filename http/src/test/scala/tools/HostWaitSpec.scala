package tools

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HostWaitSpec extends AnyFlatSpec with Matchers {

  private final class Slept { var waits: List[Long] = Nil; val sleep: Long => Unit = ms => waits = ms :: waits }

  "a parked wait" should "sleep any positive wait, however long, and none when there is nothing to wait" in {
    val slept = new Slept
    val wait  = HostWait.parked(slept.sleep)
    wait.await("a.test", 0L, "paused")
    wait.await("a.test", -5L, "paused")
    slept.waits shouldBe Nil
    wait.await("a.test", 1L, "paused")
    wait.await("a.test", 3600000L, "paused")
    slept.waits shouldBe List(3600000L, 1L)
  }

  "a wait deferred past a horizon" should "be waited out up to the horizon, and turned back beyond it, saying why" in {
    val slept = new Slept
    val wait  = HostWait.deferredPast(10.seconds, slept.sleep)
    wait.await("a.test", 10000L, "paused")
    slept.waits shouldBe List(10000L)
    val turned = the[CircuitOpenException] thrownBy wait.await("a.test", 10001L, "429 pause")
    turned.host shouldBe "a.test"
    turned.openForMs shouldBe 10001L
    turned.lastFailure shouldBe Some("429 pause")
    slept.waits shouldBe List(10000L)
  }
}
