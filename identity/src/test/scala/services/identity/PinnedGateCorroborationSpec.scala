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

  // DE kinoheld's "MIRA" [2026] {Marie Limkilde} [85′] backed Daniella Saba's 16-minute 2026 "Mira" (VenueBacking.factsRuleOut):
  // a year is every film of that year's, so another credited person or a runtime far off rules the film out.
  "A venue's facts beside the year it shares" should "back no film another credit or a runtime 30 minutes off rules out" in {
    val mira = Film("Mira", year = Some(2026), directors = Some(Seq("Marie Limkilde")), runtime = Some(85))
    def backers(listed: MeasuredListing) = new VenueBacking(Map("mira" -> Seq("venue" -> listed))).corroborating(Seq("mira"), mira, ownVenue = "nobody")
    backers(MeasuredListing("Mira", year = Some(2026))) shouldBe 1
    backers(MeasuredListing("Mira", year = Some(2026), directors = Seq("Marie Limkilde"), runtime = Some(80))) shouldBe 1
    backers(MeasuredListing("Mira", year = Some(2026), directors = Seq("Daniella Saba"))) shouldBe 0
    // a spelling of one person is no other credit ("Marc Donskoi" is "Mark Donskoy"), nor is the same name in another script
    def credited(film: String, listed: String) = new VenueBacking(Map("g" -> Seq("venue" -> MeasuredListing("Mira", year = Some(2026), directors = Seq(listed)))))
      .corroborating(Seq("g"), Film("Mira", year = Some(2026), directors = Some(Seq(film))), ownVenue = "nobody")
    credited("Mark Donskoy", "Marc Donskoi") shouldBe 1
    credited("王家衛", "Wong Kar Wai") shouldBe 1
    credited("Mark Donskoy", "Daniella Saba") shouldBe 0
    backers(MeasuredListing("Mira", year = Some(2026), runtime = Some(16))) shouldBe 0
    backers(MeasuredListing("Mira", year = Some(2026), runtime = Some(56))) shouldBe 1
    // UK "Royal Ballet: La Bayadère" [2018] [170′] beside the house's 128-minute recording: the venue bills the performance with its intervals
    def billed(filmTitle: String) = new VenueBacking(Map("g" -> Seq("venue" -> MeasuredListing("Royal Ballet: La Bayadère", year = Some(2018), runtime = Some(170)))))
      .corroborating(Seq("g"), Film(filmTitle, year = Some(2018), runtime = Some(128)), ownVenue = "nobody")
    billed("Royal Ballet: La Bayadère") shouldBe 1        // the house's own record: the venue's 170 minutes are the performance with its intervals
    billed("La Bayadère") shouldBe 0                      // a record naming no house is no relay's: 42 minutes off rules it out
    thePoint { backers(MeasuredListing("Mira", year = Some(2026), runtime = Some(55))) shouldBe 0 }
  }
}
