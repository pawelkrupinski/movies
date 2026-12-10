package tools

import java.time.{Clock, Instant, ZoneOffset}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The stamp a unit of work takes from the clock reading it made once ([[MonotonicStampSequence.nextAt]]). */
class MonotonicStampSequenceSpec extends AnyFlatSpec with Matchers {

  private val noClock = new Clock {
    override def instant(): Instant           = fail("nextAt must not read the clock")
    override def getZone: java.time.ZoneId    = ZoneOffset.UTC
    override def withZone(z: java.time.ZoneId): Clock = this
  }
  private val read = Instant.parse("2026-09-07T10:00:00.1234Z")

  "nextAt" should "stamp the reading it is handed, to the millisecond, without reading the clock" in {
    new MonotonicStampSequence(noClock).nextAt(read) shouldBe Instant.parse("2026-09-07T10:00:00.123Z")
  }

  it should "step a millisecond on from the last stamp when handed the same reading again" in {
    val sequence = new MonotonicStampSequence(noClock)
    val first    = sequence.nextAt(read)
    sequence.nextAt(read) shouldBe first.plusMillis(1)
    sequence.nextAt(read.minusSeconds(5)) shouldBe first.plusMillis(2)
  }
}
