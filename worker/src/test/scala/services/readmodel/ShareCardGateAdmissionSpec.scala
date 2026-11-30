package services.readmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ShareCardGate.Admission

/** The first-publish gate's decision for one card, without its state or its ledger. */
class ShareCardGateAdmissionSpec extends AnyFlatSpec with Matchers {
  "A card not served for the first time" should "be published, whatever hold it had" in {
    ShareCardGate.admission(firstOne = false, Some(HeldCard("r", 1L)), "r", now = 10L, holdMillis = 100L) shouldBe Admission.Publish(expired = false)
  }

  "A first-served card" should "be held from now for the hold" in {
    ShareCardGate.admission(firstOne = true, None, "r", now = 10L, holdMillis = 100L) shouldBe Admission.Hold(HeldCard("r", 110L))
  }

  it should "keep the hold it already has" in {
    ShareCardGate.admission(firstOne = true, Some(HeldCard("r", 50L)), "r", now = 10L, holdMillis = 100L) shouldBe Admission.Hold(HeldCard("r", 50L))
  }

  it should "be published, expired, once its hold has run out" in {
    ShareCardGate.admission(firstOne = true, Some(HeldCard("r", 10L)), "r", now = 10L, holdMillis = 100L) shouldBe Admission.Publish(expired = true)
  }
}
