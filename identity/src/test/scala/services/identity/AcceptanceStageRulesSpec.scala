package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, Film, MeasuredListing, Measure, Scored}
import services.identity.measures.Measure.Number
import services.identity.vocabulary.ListingDating

/** What the relay rules of the acceptance say of a billing's relay and its record's year ([[AcceptanceStageRules]]). */
class AcceptanceStageRulesSpec extends AnyFlatSpec with Matchers {
  private val acceptance = new Acceptance(IdentityCalibration.resolver)
  private val facts      = new AcceptanceFactRules(acceptance.weights, new AcceptanceTitleRules)
  private val rules      = new AcceptanceStageRules(facts)

  private def scored(film: Film, listing: MeasuredListing, measures: (String, Measure)*): Scored =
    PlainScored(Candidate(TmdbId(1), film), 0.5, measures.toMap, denial = None, listing, rank = Some(1))
  private def nutcracker(title: String, screened: Int, airDays: Seq[java.time.LocalDate] = Nil) =
    MeasuredListing(title, dating = ListingDating(screeningsSeason = Some(screened), airDays = airDays))

  "a relay billing" should "say the works and the seasons its performance can fall in" in {
    val listing = nutcracker("RBO: THE NUTCRACKER 2026", 2026)
    val relay   = listing.relayBilled.get
    rules.relaySeasons(acceptance.weighing(Seq(scored(Film("The Nutcracker"), listing)))) shouldBe
      s"works ${relay.works.toSeq.sorted.mkString(",")}, seasons 2025,2026"
    relay.works should not be empty
  }

  "a billing of no relay" should "have no relay's records, works or seasons, and no copied credit" in {
    val listing = MeasuredListing("The Nutcracker", dating = ListingDating(screeningsSeason = Some(2026)))
    listing.relayBilled shouldBe None
    val record  = scored(Film("The Nutcracker"), listing, "director" -> Measure.Category("different"))
    val weighed = acceptance.weighing(Seq(record))
    rules.relayRecords(weighed) shouldBe empty
    rules.relaySeasons(weighed) shouldBe ""
    rules.creditsItsDirector(weighed, record) shouldBe false
  }

  "a relay's record" should "airs the year it states unless the page is kept from a stale season and the record aired on its day" in {
    val far     = "year.distance" -> Number(5)
    val record  = Film("The Nutcracker", year = Some(2021), released = Some(java.time.LocalDate.of(2026, 12, 10)))
    val stale   = nutcracker("Royal Ballet 2023/24: The Nutcracker", 2026, Seq(java.time.LocalDate.of(2026, 12, 10)))
    stale.billsAStaleSeason shouldBe true
    stale.relayBilled.exists(_.airedOn(record)) shouldBe true
    rules.airsTheYearItStates(stale, scored(record, stale, far)) shouldBe true
    rules.airsTheYearItStates(stale, scored(record, stale, "year.distance" -> Number(0))) shouldBe true
    val fresh = nutcracker("Royal Ballet 2025/26: The Nutcracker", 2026, Seq(java.time.LocalDate.of(2026, 12, 10)))
    rules.airsTheYearItStates(fresh, scored(record, fresh, far)) shouldBe false
    val another = scored(record.copy(released = Some(java.time.LocalDate.of(2020, 1, 1))), stale, far)
    rules.airsTheYearItStates(stale, another) shouldBe false
  }
}
