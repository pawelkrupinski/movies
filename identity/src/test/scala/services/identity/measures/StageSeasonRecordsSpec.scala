package services.identity.measures

import java.time.LocalDate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.ListingDating

/** The season a stage house's relay airs in, read off a listing's screenings and billing: each rule's every condition. */
class StageSeasonRecordsSpec extends AnyFlatSpec with Matchers {
  private val aired       = LocalDate.of(2026, 10, 17)
  private val metMacbeth  = Film("The Metropolitan Opera 2026/27: Macbeth", year = Some(2026), released = Some(aired))
  private def revival(airDays: LocalDate*) =
    MeasuredListing("MET Opera: Macbeth (Verdi)", year = Some(2014), dating = ListingDating(screenedSeason = Some(2026), airDays = airDays))

  "a house's record of the season a listing screens in" should "air within three days of a screening, either side" in {
    StageSeasonRecords.screenedSeasonRecord(revival(aired.plusDays(3)), metMacbeth) shouldBe true
    StageSeasonRecords.screenedSeasonRecord(revival(aired.minusDays(3)), metMacbeth) shouldBe true
    StageSeasonRecords.screenedSeasonRecord(revival(aired.plusDays(4)), metMacbeth) shouldBe false
  }

  it should "air on any one of its screenings' days, and need no day where the listing's year is near" in {
    StageSeasonRecords.screenedSeasonRecord(revival(aired.plusMonths(4), aired), metMacbeth) shouldBe true
    StageSeasonRecords.screenedSeasonRecord(revival(), metMacbeth) shouldBe true
  }

  it should "be no record of no air day, nor one naming no stage work" in {
    StageSeasonRecords.screenedSeasonRecord(revival(aired), metMacbeth.copy(released = None)) shouldBe false
    StageSeasonRecords.screenedSeasonRecord(revival(), Film("The Metropolitan Opera 2026/27", year = Some(2026))) shouldBe false
  }

  private val romeo      = Film("Royal Ballet & Opera 2026/27: Romeo and Juliet", year = Some(2027))
  private def bare(season: Option[Int], year: Option[Int] = None) =
    MeasuredListing("Romeo and Juliet", year = year, dating = ListingDating(screenedSeason = season))

  "a bare work's season record" should "be the house's record of the work, of the season its screenings fall in" in {
    StageSeasonRecords.bareWorksSeasonRecord(bare(Some(2026)), romeo) shouldBe true
  }

  it should "be none for a billing stating a year, screening in no season or another, or a record naming no work" in {
    StageSeasonRecords.bareWorksSeasonRecord(bare(Some(2026), year = Some(2026)), romeo) shouldBe false
    StageSeasonRecords.bareWorksSeasonRecord(bare(None), romeo) shouldBe false
    StageSeasonRecords.bareWorksSeasonRecord(bare(Some(2025)), romeo) shouldBe false
    StageSeasonRecords.bareWorksSeasonRecord(bare(Some(2026)), Film("Royal Ballet & Opera 2026/27", year = Some(2027))) shouldBe false
  }

  "a bare billing" should "be one when any of its own titles, its title or its raw one, is a stage work alone" in {
    StageSeasonRecords.barelyTimed(MeasuredListing("Lord Of The Rings: The Fellowship Of The Ring", rawTitle = Some("Romeo and Juliet"))) shouldBe true
    StageSeasonRecords.barelyTimed(MeasuredListing("Lord Of The Rings: The Fellowship Of The Ring")) shouldBe false
  }

  "a relay's banner year" should "be the year of the piece beside the work, never the work's own" in {
    StageSeasonRecords.bannerYear(MeasuredListing("RBO live 2027: Macbeth 2026")) shouldBe Some(2027)
  }
}
