package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.concurrent.duration.*

/** A host's slots, one at a time: each take moves the host's next free slot on by the interval from no earlier than now, and a slot past the horizon is handed back untaken. */
class FleetHostPaceSpec extends AnyFlatSpec with Matchers {
  private val now      = Instant.parse("2026-12-26T10:00:00Z")
  private val interval = 500.millis

  "the slot of a request" should "be the next free slot when it is still ahead, else now" in {
    FleetHostPace.slotOf(None, now) shouldBe now
    FleetHostPace.slotOf(Some(now.minusMillis(1)), now) shouldBe now
    FleetHostPace.slotOf(Some(now), now) shouldBe now
    FleetHostPace.slotOf(Some(now.plusMillis(1)), now) shouldBe now.plusMillis(1)
  }

  "an in-memory pace" should "hand a host one slot an interval, the first at once" in {
    val pace = new InMemoryFleetHostPace
    pace.take("a.example", interval, Duration.Inf, now) shouldBe Right(now)
    pace.take("a.example", interval, Duration.Inf, now) shouldBe Right(now.plusMillis(500))
    pace.take("a.example", interval, Duration.Inf, now) shouldBe Right(now.plusMillis(1000))
    pace.take("a.example", interval, Duration.Inf, now.plusSeconds(60)) shouldBe Right(now.plusSeconds(60))
  }

  it should "keep each host's slots apart" in {
    val pace = new InMemoryFleetHostPace
    pace.take("a.example", interval, Duration.Inf, now) shouldBe Right(now)
    pace.take("b.example", interval, Duration.Inf, now) shouldBe Right(now)
    pace.take("a.example", interval, Duration.Inf, now) shouldBe Right(now.plusMillis(500))
  }

  it should "hand back, untaken, a slot past a finite horizon, and take one exactly at it" in {
    val pace = new InMemoryFleetHostPace
    val horizon: Duration = 1.second
    pace.take("a.example", interval, horizon, now) shouldBe Right(now)                     // next slot: +500
    pace.take("a.example", interval, horizon, now) shouldBe Right(now.plusMillis(500))     // next slot: +1000, exactly the horizon
    pace.take("a.example", interval, horizon, now) shouldBe Right(now.plusMillis(1000))    // taken: it is AT the horizon; next +1500
    pace.take("a.example", interval, horizon, now) shouldBe Left(now.plusMillis(1500))     // past it: handed back
    pace.take("a.example", interval, horizon, now) shouldBe Left(now.plusMillis(1500))     // and nothing was reserved by asking
    pace.take("a.example", interval, horizon, now.plusMillis(1500)) shouldBe Right(now.plusMillis(1500))
  }

  "a host's document" should "carry its next slot, and none when there is no such field" in {
    val document = MongoFleetHostPace.encode("a.example", now)
    document.get("_id").map(_.asString.getValue) shouldBe Some("a.example")
    MongoFleetHostPace.nextOf(document) shouldBe Some(now)
    MongoFleetHostPace.nextOf(org.mongodb.scala.bson.collection.immutable.Document("_id" -> "a.example")) shouldBe None
    MongoFleetHostPace.Collection shouldBe "fleet_host_pace"
  }
}
