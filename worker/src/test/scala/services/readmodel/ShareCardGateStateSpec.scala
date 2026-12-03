package services.readmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ShareCardGate.{Admission, GateState, Landing}

/** The first-publish gate's state steps, pure: what each decision leaves of the holds and the pending marks. */
class ShareCardGateStateSpec extends AnyFlatSpec with Matchers {
  "A first card" should "be held from now, keep its running hold, and publish pending once the hold ran out" in {
    val (held, first) = GateState.admit(GateState.empty, "c", "row", firstOne = true, now = 100, holdMillis = 50)
    first shouldBe Admission.Hold(HeldCard("row", 150))
    held.held shouldBe Map("c" -> HeldCard("row", 150))
    GateState.admit(held, "c", "row", firstOne = true, now = 120, holdMillis = 50)._1 shouldBe held
    val (published, expired) = GateState.admit(held, "c", "row", firstOne = true, now = 150, holdMillis = 50)
    expired shouldBe Admission.Publish(expired = true)
    published shouldBe GateState(Map.empty, Set("c"))
  }

  "Any other card" should "publish at once, dropping a hold it had, without a pending mark" in {
    val held = GateState(Map("c" -> HeldCard("row", 150)), Set.empty)
    GateState.admit(held, "c", "row", firstOne = false, now = 10, holdMillis = 50) shouldBe ((GateState.empty, Admission.Publish(expired = false)))
  }

  "A pending card" should "stop being pending once its share card lands, and say so once" in {
    val pending = GateState(Map.empty, Set("c"))
    GateState.landed(pending, "c", present = false) shouldBe ((pending, Landing(stillPending = true, nowLanded = false)))
    GateState.landed(pending, "c", present = true) shouldBe ((GateState.empty, Landing(stillPending = false, nowLanded = true)))
    GateState.landed(GateState.empty, "c", present = true) shouldBe ((GateState.empty, Landing(stillPending = false, nowLanded = false)))
  }

  "The state" should "drop the holds a row no longer produces, expire one hold, and forget a card" in {
    val state = GateState(Map("a" -> HeldCard("r1", 10), "b" -> HeldCard("r1", 20), "c" -> HeldCard("r2", 5)), Set("p"))
    state.withoutHoldsOf("r1", Set("a")).held.keySet shouldBe Set("a", "c")
    state.expiredAt("b", now = 3)._2 shouldBe Some("r1")
    state.expiredAt("b", now = 3)._1.expiredRows(3) shouldBe Set("r1")
    state.expiredAt("none", now = 3) shouldBe ((state, None))
    state.expiredRows(10) shouldBe Set("r1", "r2")
    state.without("a").held.keySet shouldBe Set("b", "c")
    state.without("p").pending shouldBe empty
    state.withPending("q").pending shouldBe Set("p", "q")
  }
}
