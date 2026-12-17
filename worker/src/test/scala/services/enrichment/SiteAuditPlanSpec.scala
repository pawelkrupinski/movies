package services.enrichment

import models.{MovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import SiteRatings.{AuditPlan, Corrected, Dropped, Found, Kept, NoUrl, Page}
import tools.ThePoint.thePoint

/** What an audit does to a row, decided from the row and what the site finds now. */
class SiteAuditPlanSpec extends AnyFlatSpec with Matchers {
  private val columns = RatingColumns.Filmweb
  private val u1      = "https://www.filmweb.pl/film/A-2020-1"
  private val u2      = "https://www.filmweb.pl/film/B-2021-2"
  private def row(url: Option[String] = None, rating: Option[Double] = None) =
    MovieRecord(tmdbId = Some(TmdbId(42)), filmwebUrl = url, filmwebRating = rating)
  private def plan(r: MovieRecord, found: Option[Found[Double]]): AuditPlan = SiteRatings.auditPlan(columns, r, found)

  "An audit" should "keep a link found again and touch nothing" in {
    val p = plan(row(Some(u1), Some(7.0)), Some(Found.Link(u1)))
    thePoint {
      p.outcome shouldBe Kept(u1)
      p.write shouldBe None
      p.retrigger shouldBe false
    }
  }

  it should "backfill a page read whole, keeping the stored score the page lacks, and announce it" in {
    val r = row(Some(u1), Some(7.0))
    val p = plan(r, Some(Found.Whole(u1, Page(None, Some(models.SourceData(title = Some("T")))))))
    thePoint {
      p.outcome shouldBe Kept(u1)
      p.retrigger shouldBe true
      p.write.map(_(r)).flatMap(_.filmwebRating) shouldBe Some(7.0)
      p.write.map(_(r)).exists(_.data.contains(models.Filmweb)) shouldBe true
    }
  }

  it should "not write a page that changes nothing" in {
    val r = row(Some(u1), Some(7.0))
    thePoint {
      plan(r, Some(Found.Whole(u1, Page(Some(7.0), None)))).write shouldBe None
    }
  }

  it should "correct a different link, taking the page's score, and announce it" in {
    val r = row(Some(u1), Some(7.0))
    val p = plan(r, Some(Found.Whole(u2, Page(Some(8.0), None))))
    thePoint {
      p.outcome shouldBe Corrected(u1, u2)
      p.retrigger shouldBe true
      p.write.map(_(r)).map(r => (r.filmwebUrl, r.filmwebRating)) shouldBe Some((Some(u2), Some(8.0)))
    }
  }

  it should "report a first discovery as kept" in {
    val p = plan(row(), Some(Found.Link(u2)))
    thePoint {
      p.outcome shouldBe Kept(u2)
      p.write.map(_(row())).flatMap(_.filmwebUrl) shouldBe Some(u2)
    }
  }

  it should "drop a stored link the site no longer finds, without announcing it" in {
    val r = row(Some(u1), Some(7.0))
    val p = plan(r, None)
    thePoint {
      p.outcome shouldBe Dropped(u1)
      p.retrigger shouldBe false
      p.write.map(_(r)).map(r => (r.filmwebUrl, r.filmwebRating)) shouldBe Some((None, None))
    }
  }

  it should "find nothing to do for a row with no link and none found" in {
    thePoint {
      plan(row(), None) shouldBe AuditPlan(None, retrigger = false, NoUrl)
    }
  }
}
