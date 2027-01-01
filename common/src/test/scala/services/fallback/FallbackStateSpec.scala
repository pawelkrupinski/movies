package services.fallback

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

class FallbackStateSpec extends AnyFlatSpec with Matchers {

  "FallbackState.initial" should "be a venue not on its fallback, with no spell and no history" in {
    FallbackState.initial("Multikino", "Filmweb", Some("2180")) shouldBe FallbackState(
      cinema = "Multikino", active = false, fallbackSource = "Filmweb", fallbackRef = Some("2180"), failingSince = None,
      since = None, lastReason = None, consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = Instant.EPOCH, history = Nil)
  }
}
