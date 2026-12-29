package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, MeasuredListing, RelayStage, SourceReliability, StageRelays, StageSeasonRecords, WorkMeasures}
import services.identity.vocabulary.{CatalogueId, ListingDating}

/** The readings of a billing's title as a work, a stage work or a relay, and whose claim its ids make. */
class StageAndWorkReadsSpec extends AnyFlatSpec with Matchers {

  "an original title the venue publishes" should "name the film's work when it is the work before the film's subtitle" in {
    val billed = MeasuredListing("Ein Hund namens Quill", originalTitle = Some("Quill"))
    WorkMeasures.originalTitleIsWorkOf(billed, Film("Quill - Ein Freund für's Leben")) should not be empty
    WorkMeasures.originalTitleIsWorkOf(billed, Film("Another film")) shouldBe None
  }

  "two billings of one work" should "share it under different subtitles" in {
    WorkMeasures.sharesWork(MeasuredListing("Cabinet des curiosités - Gabinet osobliwości"), Film("Cabinet des curiosités - Cabinet of Curiosities")) shouldBe true
    WorkMeasures.sharesWork(MeasuredListing("Cabinet des curiosités - Gabinet osobliwości"), Film("Another work here - Cabinet of Curiosities")) shouldBe false
  }

  "a title" should "name the stage works its pieces and a film's titles name" in {
    StageRelays.stageWorks(MeasuredListing("The Nutcracker")) should not be empty
    StageRelays.stageWorks(Film("The Nutcracker")) should not be empty
    StageRelays.stageWorks(MeasuredListing("Lalka")) shouldBe empty
  }

  "a relay billing a house in particular" should "say so, and one of a banner alone not" in {
    val particular = RelayStage.of(MeasuredListing("Royal Ballet: The Nutcracker 2026", dating = ListingDating(screeningsSeason = Some(2026)))).get
    particular.particular shouldBe true
    particular.copy(houses = Nil).particular shouldBe false
  }

  "a bare work's billing" should "be spelt as another's relay of it by the same house, not by another" in {
    val season = ListingDating(screeningsSeason = Some(2026))
    def relay(title: String) = MeasuredListing(title, dating = season)
    RelayStage.oneRelaySpeltAlike(relay("Royal Ballet & Opera 2026/27: Swan Lake"), relay("The Royal Ballet and Opera 2026/27: Swan Lake")) shouldBe true
    RelayStage.oneRelaySpeltAlike(relay("Royal Ballet & Opera 2026/27: Swan Lake"), relay("Metropolitan Opera 2026/27: Swan Lake")) shouldBe false
  }

  "a bare billing of a stage work" should "be the season record of the season it screens in" in {
    val bare = MeasuredListing("Romeo and Juliet", dating = ListingDating(screeningsSeason = Some(2026), screenedSeason = Some(2026)))
    StageSeasonRecords.bareWorksSeasonRecord(bare, Film("Royal Ballet & Opera 2026/27: Romeo and Juliet")) shouldBe true
    StageSeasonRecords.bareWorksSeasonRecord(bare, Film("Royal Ballet & Opera 2024/25: Romeo and Juliet")) shouldBe false
  }

  "a feed's claim" should "be stated by a catalogue id or a page of its own, and not by a venue's own" in {
    SourceReliability.feedStated(Seq(CatalogueId(services.identity.vocabulary.CatalogueSources.Cineamo, "903746m")), None) shouldBe true
    SourceReliability.feedStated(Nil, None) shouldBe false
  }
}
