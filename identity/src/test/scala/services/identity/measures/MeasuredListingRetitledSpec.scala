package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** `MeasuredListing.retitled`: one reading applied to both billings a listing carries. */
class MeasuredListingRetitledSpec extends AnyFlatSpec with Matchers {

  "retitled" should "read the title and the raw title alike, leaving the rest of the listing" in {
    val listing = MeasuredListing(title = "Carmen ENCORE", rawTitle = Some("The Met: Carmen ENCORE"), year = Some(2026))
    val read    = listing.retitled(_.replace(" ENCORE", ""))
    thePoint {
      read.title shouldBe "Carmen"
      read.rawTitle shouldBe Some("The Met: Carmen")
      read.year shouldBe Some(2026)
    }
  }

  it should "leave an absent raw title absent" in {
    thePoint {
      MeasuredListing(title = "Carmen").retitled(_.toUpperCase(java.util.Locale.ROOT)).rawTitle shouldBe None
    }
  }
}
