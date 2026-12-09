package services.identityvenuepages

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.FilmDetail

class VenuePageIndexHeldSpec extends AnyFlatSpec with Matchers {

  private val first = ("g", "a")
  private val second = ("g", "b")
  private val detail = FilmDetail(synopsis = Some("x"))

  "Held.movedBy" should "report nothing for the first scan, the baseline" in {
    VenuePageIndex.Held(Map.empty, VenuePageIndex.Scan.Unscanned, complete = false).movedBy(Map(first -> Some(detail))) shouldBe empty
  }

  it should "report the answers a later scan changed, added or dropped" in {
    val held = VenuePageIndex.Held(Map(first -> Some(detail), second -> None), VenuePageIndex.Scan.Scanned, complete = true)
    held.movedBy(Map(first -> Some(detail), second -> Some(detail))) shouldBe Set(second)
    held.movedBy(Map(first -> Some(detail))) shouldBe Set(second)
  }

  "Held.reconciled" should "be None when the page's answer is already held" in {
    VenuePageIndex.Held(Map(first -> Some(detail)), VenuePageIndex.Scan.Scanned, complete = true).reconciled(first, Some(Some(detail))) shouldBe None
  }

  it should "hold a new answer, and drop the answer of a page gone from the store" in {
    val held = VenuePageIndex.Held(Map(first -> Some(detail)), VenuePageIndex.Scan.Scanned, complete = true)
    held.reconciled(second, Some(None)).map(_.answers) shouldBe Some(Map(first -> Some(detail), second -> None))
    held.reconciled(first, None).map(_.answers) shouldBe Some(Map.empty)
  }
}
