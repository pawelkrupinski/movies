package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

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
}
