package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{ListingDating, TitleDecorations}

/** What a listing reads of its own billing, and when two listings' title inputs are the same ones. */
class MeasuredListingSpec extends AnyFlatSpec with Matchers {

  "a billing with no event words" should "have no words beside them either" in {
    val plain = MeasuredListing("Lalka")
    plain.eventWords shouldBe empty
    plain.nonEventWords shouldBe empty
  }

  "a listing's title inputs" should "equal another's over the same titles and the same decorations" in {
    val listing = MeasuredListing("Lalka", rawTitle = Some("Lalka (2026)"), originalTitle = Some("The Doll"), searchTitles = Seq("lalka"))
    val inputs  = new MeasuredListing.TitleInputs(listing)
    val same    = new MeasuredListing.TitleInputs(listing.copy(runtime = Some(162)))
    inputs shouldBe same
    inputs.hashCode shouldBe same.hashCode
    inputs should not be new MeasuredListing.TitleInputs(listing.copy(title = "Diuna"))
    inputs should not be new MeasuredListing.TitleInputs(listing.copy(rawTitle = None))
    inputs should not be new MeasuredListing.TitleInputs(listing.copy(originalTitle = None))
    inputs should not be new MeasuredListing.TitleInputs(listing.copy(searchTitles = Nil))
    inputs should not be new MeasuredListing.TitleInputs(listing.copy(decorations = services.identity.vocabulary.TitleDecorations.resolver))
    inputs.equals("Lalka") shouldBe false
  }
  "an original title" should "stand apart with none published, or as a whole piece of the billing" in {
    MeasuredListing("Lalka").originalStandsApart shouldBe true
    MeasuredListing("Legend (1986)", originalTitle = Some("Legend")).originalStandsApart shouldBe true
  }

  it should "share nothing billed only when it shares no word with every title the venue published" in {
    // The raw title bills "Podróżnik", the title does not: the original is a spelling of one of them.
    MeasuredListing("Mossafer", rawTitle = Some("Podróżnik - Mossafer"), originalTitle = Some("Podróżnik")).originalSharesNothingBilled shouldBe false
    MeasuredListing("Mossafer", originalTitle = Some("Podróżnik")).originalSharesNothingBilled shouldBe true
  }

  it should "translate the billing when it is a cognate of one billed title, whatever the other" in {
    MeasuredListing("Lalka", rawTitle = Some("Tha Doll Hous"), originalTitle = Some("The Doll House")).originalTranslatesBilled shouldBe true
  }

  it should "be a fact beside the title when it is not the title again" in {
    MeasuredListing("Lalka", originalTitle = Some("The Doll")).publishesAFact shouldBe true
  }

  it should "keep the billing's numbers apart from the billing's own only when it stands apart" in {
    val listing = MeasuredListing("Mossafer", originalTitle = Some("Podróżnik 2"))
    listing.numberedShapes should not be listing.copy(originalTitle = None).numberedShapes
    listing.numberedBilledShapes shouldBe listing.numberedShapes
  }

  "a billing's performance pieces" should "be the pieces of a performance it bills, none of a film" in {
    val cabaret = MeasuredListing("Kabaret Moralnego Niepokoju").performancePieces
    cabaret.map(piece => (piece._1, piece._3)) shouldBe Seq(("Kabaret Moralnego Niepokoju", true))
    cabaret.map(_._2) shouldBe Seq(IdentityMeasures.countedWords("Kabaret Moralnego Niepokoju"))
    MeasuredListing("Lalka").performancePieces shouldBe empty
  }

  "a season the title names" should "be stale only more than one season before the one it screens in" in {
    def stale(title: String, screened: Option[Int]) =
      MeasuredListing(title, dating = ListingDating(screeningsSeason = screened)).billsAStaleSeason
    stale("Royal Opera House 2024/25: Tosca", Some(2026)) shouldBe true
    stale("Royal Opera House 2025/26: Tosca", Some(2026)) shouldBe false
    stale("Tosca", Some(2026)) shouldBe false
    stale("Royal Opera House 2024/25: Tosca", None) shouldBe false
  }

  "a billing's printless titles" should "be the titles billing a print, the print off, and none without one" in {
    MeasuredListing("Tschaikowsky - Genie und Wahnsinn (35mm)").printless shouldBe Seq("Tschaikowsky - Genie und Wahnsinn")
    MeasuredListing("Lalka").printless shouldBe empty
  }

  "an anniversary's film year" should "be the screening year less the anniversary's, unless the listing states a year" in {
    val host = MeasuredListing("The Host: 20th Anniversary", dating = ListingDating(anniversaryScreeningYear = Some(2026)))
    host.anniversaryFilmYear shouldBe Some(2006)
    host.copy(year = Some(2006)).anniversaryFilmYear shouldBe None
  }

  "a title naming no stage house" should "be no relay" in {
    MeasuredListing("Lalka").relay shouldBe StageRelays.Relay.Unbilled
  }

  "a learned decoration" should "leave the words of what it decorates" in {
    val luna = MeasuredListing("KINO SENIORA | Primetime", decorations = TitleDecorations(Set(Seq("kino", "seniora")), Set.empty))
    luna.undecoratedWords shouldBe Seq(Seq("primetime"))
  }

  "a listing with no learned decorations" should "have no shapes only decorations leave" in {
    MeasuredListing("KINO SENIORA | Primetime").decoratedOnlyShapes shouldBe empty
  }

  "the credits beside the year" should "be the directors' own parse when no pooled read took other credits" in {
    val listing = MeasuredListing("Lalka", directors = Seq("Wojciech Has"))
    listing.creditsBesideYear should be theSameInstanceAs listing.directorCredits
  }
}
