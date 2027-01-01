package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The schema.org `duration` ("PT2H33M") the Flicks film page falls back on when its hero line states no minutes. */
class FlicksIsoMinutesSpec extends AnyFlatSpec with Matchers {

  "An ISO-8601 duration" should "read as hours and minutes together" in {
    FlicksFilmPage.isoMinutes("PT2H33M") shouldBe Some(153)
  }

  it should "read as hours alone or minutes alone" in {
    FlicksFilmPage.isoMinutes("PT2H") shouldBe Some(120)
    thePoint {
      FlicksFilmPage.isoMinutes("PT95M") shouldBe Some(95)
    }
  }
}
