package services.identityprojection

import models.{Country, FilmId, ListingKey, StoredMovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Resolution
import services.identity.{LiveProjectionIndex, TakeChange, TakeChangeLines}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The lines of the listings a projection left on no film: none when it left none, a bounded number when it left many. */
class ProjectionTakeReportsSpec extends AnyFlatSpec with Matchers {
  private val lines = new TakeChangeLines(Country.Poland, settings.CommitSha("0e41a4812"))
  private def unplacedLines(unplaced: Seq[TakeChange.Unplaced]) = ProjectionTakeReports.unplacedLines(unplaced,
    Resolution(Nil, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), Seq(StoredMovieRecord("Dune", Some(2021), models.MovieRecord(), FilmId("f1"))),
    new LiveProjectionIndex(titleNormalizer), "scrape", lines)

  "The lines of the listings left on no film" should "be none when none was left, and name each film they left" in {
    unplacedLines(Nil) shouldBe Nil
    val left = unplacedLines(Seq(TakeChange.Unplaced(ListingKey.Published("Kino Muza", "Diuna", None, Nil), FilmId("f1"), Some(TmdbId(5)))))
    left should have size 1
    left.head.message should (include("Kino Muza | Diuna") and include("Dune") and include("(f1)"))
  }

  it should "stop at the most one projection logs" in {
    val many = (1 to ProjectionTakeReports.TakeChangesLogged + 5).map(i => TakeChange.Unplaced(ListingKey.Published("Kino Muza", s"Film $i", None, Nil), FilmId("f1"), None))
    unplacedLines(many) should have size ProjectionTakeReports.TakeChangesLogged
  }
}
