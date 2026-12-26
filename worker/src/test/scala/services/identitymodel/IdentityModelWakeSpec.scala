package services.identitymodel

import java.time.Instant

import scala.concurrent.duration.*

import models.ListingKey
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identitymodel.IdentityModelService.WakePlan

/** When the model's drain is due after an event, decided over the instants: no scheduler, no clock. */
class IdentityModelWakeSpec extends AnyFlatSpec with Matchers {
  private val settle = 10.seconds

  "the first event of a burst" should "start the burst and be drained a quiet moment later" in {
    IdentityModelService.wakePlan(None, now = 1000L, dueAt = None, burstSince = 0L, settle) shouldBe WakePlan(1000L, 3000L, replace = true)
  }

  "a later event of the burst" should "move the drain on, never past the settle cap after the burst's first" in {
    IdentityModelService.wakePlan(None, now = 9000L, dueAt = Some(5000L), burstSince = 1000L, settle) shouldBe WakePlan(1000L, 11000L, replace = true)
  }

  "a deadline" should "replace only a drain due later, and never start a burst" in {
    val at = Some(Instant.ofEpochMilli(8000L))
    IdentityModelService.wakePlan(at, now = 1000L, dueAt = Some(5000L), burstSince = 400L, settle) shouldBe WakePlan(400L, 8000L, replace = false)
    IdentityModelService.wakePlan(at, now = 1000L, dueAt = Some(9000L), burstSince = 400L, settle) shouldBe WakePlan(400L, 8000L, replace = true)
    IdentityModelService.wakePlan(at, now = 1000L, dueAt = None, burstSince = 400L, settle).replace shouldBe true
    IdentityModelService.wakePlan(at, now = 1000L, dueAt = Some(8000L), burstSince = 400L, settle).replace shouldBe false
  }

  "a drain" should "be worth resolving when a venue, an observation or a promotion moved" in {
    IdentityModelService.worthResolving(0, 0, 0) shouldBe false
    Seq((1, 0, 0), (0, 1, 0), (0, 0, 1)).foreach((v, c, p) => IdentityModelService.worthResolving(v, c, p) shouldBe true)
  }

  "the keys a drain lets go" should "leave the held listings' stand-ins and name the released ones no longer standing" in {
    def key(raw: String): ListingKey = ListingKey.Published("Helios", raw, None, Nil)
    val held = Map("Helios" -> Set(key("a"), key("b"), key("c")))
    val gone = IdentityModelService.leaving(Seq("Helios" -> Nil), venue => held.getOrElse(venue, Set.empty), standing = Set(key("b")),
      releasedStandIns = Seq(key("d"), key("b")))
    gone.toSet shouldBe Set(key("a"), key("c"), key("d"))
  }
}
