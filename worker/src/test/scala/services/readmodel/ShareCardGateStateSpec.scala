package services.readmodel

import models.CardId

import models.FilmId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ShareCardGate.{Admission, GateState, Landing}

/** The first-publish gate's state steps, pure: each card's decision, and what it leaves of the holds and the pending marks. */
class ShareCardGateStateSpec extends AnyFlatSpec with Matchers {
  "A first card" should "be held from now, keep its running hold, and publish pending once the hold ran out" in {
    val (held, first) = GateState.empty.held(CardId("c"), FilmId("row"), now = 100, holdMillis = 50)
    first shouldBe Admission.Hold(HeldCard(FilmId("row"), 150))
    held.held shouldBe Map(CardId("c") -> HeldCard(FilmId("row"), 150))
    held.held(CardId("c"), FilmId("row"), now = 120, holdMillis = 50) shouldBe ((held, Admission.Hold(HeldCard(FilmId("row"), 150))))
    val (published, expired) = held.held(CardId("c"), FilmId("row"), now = 150, holdMillis = 50)
    expired shouldBe Admission.Expired
    published shouldBe GateState(Map.empty, Set(CardId("c")))
  }

  "Any other card" should "publish at once, dropping a hold it had, without a pending mark" in {
    val held = GateState(Map(CardId("c") -> HeldCard(FilmId("row"), 150)), Set.empty)
    held.published(CardId("c")) shouldBe GateState.empty
  }

  "A pending card" should "stop being pending once its share card lands, and say so once" in {
    val pending = GateState(Map.empty, Set(CardId("c")))
    pending.landed(CardId("c"), None) shouldBe ((pending, Landing(stillPending = true, nowLanded = false)))
    pending.landed(CardId("c"), Some("v")) shouldBe ((GateState.empty, Landing(stillPending = false, nowLanded = true)))
    GateState.empty.landed(CardId("c"), Some("v")) shouldBe ((GateState.empty, Landing(stillPending = false, nowLanded = false)))
  }

  "The state" should "drop the holds a row no longer produces, expire one hold, and forget a card" in {
    val state = GateState(Map(CardId("a") -> HeldCard(FilmId("r1"), 10), CardId("b") -> HeldCard(FilmId("r1"), 20), CardId("c") -> HeldCard(FilmId("r2"), 5)), Set(CardId("p")))
    state.withoutHoldsOf(FilmId("r1"), Set(CardId("a"))).held.keySet shouldBe Set(CardId("a"), CardId("c"))
    state.expiredAt(CardId("b"), now = 3)._2 shouldBe Some(FilmId("r1"))
    state.expiredAt(CardId("b"), now = 3)._1.expiredRows(3) shouldBe Set(FilmId("r1"))
    state.expiredAt(CardId("none"), now = 3) shouldBe ((state, None))
    state.expiredRows(10) shouldBe Set(FilmId("r1"), FilmId("r2"))
    state.without(CardId("a")).held.keySet shouldBe Set(CardId("b"), CardId("c"))
    state.without(CardId("p")).pending shouldBe empty
    state.withPending(CardId("q")).pending shouldBe Set(CardId("p"), CardId("q"))
  }
}
