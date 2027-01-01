package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.measures.IdentityMeasures.ListingFilm
import services.identity.measures.{BannerHouses, Candidate, Film, IdentityMeasures, MeasuredListing, Scored}

/** What a scored candidate's facts weigh against it, and which of them count beside a record that answers only some. */
class EvidenceWeightsSpec extends AnyFlatSpec with Matchers {
  private val weights = new EvidenceWeights(IdentityCalibration.resolver)
  private val listing = MeasuredListing("Lalka", year = Some(2026), runtime = Some(162))
  private def scored(id: Int, film: Film): Scored = {
    val measures = IdentityMeasures.listingFilm(listing, film, Some(1), 0, 0, BannerHouses(Map.empty))
    PlainScored(Candidate(TmdbId(id), film), IdentityCalibration.resolver.probability(ListingFilm, measures), measures, denial = None, listing, Some(1))
  }
  private val fits     = scored(1, Film("Lalka", year = Some(2026), runtime = Some(162)))
  private val misdated = scored(2, Film("Lalka", year = Some(1995), runtime = Some(162)))
  private val unstated = scored(3, Film("Lalka", year = Some(2026)))

  "The facts weighing against a candidate" should "name each published fact that counts against it, and none that fits or is missing" in {
    weights.against(fits) shouldBe empty
    weights.against(misdated).map(_.takeWhile(_ != '=')) shouldBe Seq("year.delta")
    thePoint { weights.against(unstated) shouldBe empty }
  }

  "The facts a record answers" should "leave out what the record states no value for, and count the rest as the candidate's own" in {
    weights.factsAnswered(fits, misdated) shouldBe weights.facts(fits)
    weights.factsAnswered(fits, unstated) should not be weights.facts(fits)
    thePoint { weights.factsAnswered(fits, unstated) shouldBe weights.facts(fits.copy(measures = fits.measures - "runtime.delta")) }
  }

  "What the priors lend a ranking's picked candidate" should "weigh it against the eligible candidates, and the calibrated rule take it at that" in {
    val weighing = new AcceptanceRule.Weighing(Seq(fits, misdated), weights)
    weighing.lentTo(fits) shouldBe weights.priorsLent(fits, Seq(fits, misdated))
    weighing.lentTo(fits) should be >= fits.probability
    val acceptance = new Acceptance(IdentityCalibration.resolver)
    acceptance.calibrated(Seq(fits, misdated)).toOption.map(_._2) shouldBe Some(weighing.lentTo(fits)).filter(IdentityCalibration.resolver.showsRatings)
  }
}
