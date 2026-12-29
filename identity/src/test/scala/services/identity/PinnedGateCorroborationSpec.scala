package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.measures.{Film, MeasuredListing, PinnedGateMeasures}

/** The venues whose own facts back a film, as the stored confidence reads them ([[PinnedGateMeasures.corroborating]]): its
 *  exact year, stated by the venue or bracketed in its title, or a credit of its director. */
class PinnedGateCorroborationSpec extends AnyFlatSpec with Matchers {
  private val candyman = Film("Candyman", year = Some(2021), directors = Some(Seq("Nia DaCosta")))
  private val group = Seq(
    "year" -> MeasuredListing("Candyman", year = Some(2021)),
    "bracketed" -> MeasuredListing("Candyman (2021)"),
    "director" -> MeasuredListing("Candyman", directors = Seq("Nia DaCosta")),
    "other year" -> MeasuredListing("Candyman", year = Some(1992)),
    "bare" -> MeasuredListing("Candyman"))

  "The venues backing a film" should "be those stating its year, bracketing it or crediting its director" in {
    PinnedGateMeasures.corroborating(candyman, group) shouldBe Set("year", "bracketed", "director")
  }

  it should "count the others only, beside a venue's own" in {
    PinnedGateMeasures.corroboratingVenues(candyman, group, "year") shouldBe 2
    thePoint { PinnedGateMeasures.corroboratingVenues(candyman, group, "bare") shouldBe 3 }
  }
}
