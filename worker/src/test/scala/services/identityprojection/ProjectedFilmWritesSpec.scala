package services.identityprojection

import java.time.Instant

import ch.qos.logback.classic.Level
import models.{FilmId, MovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.evidence.LatestTitleYear
import services.identity.ProjectedFilm
import services.movies.{HydratedMovieCache, InMemoryMovieRepository, WriteOutcome}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** A film a projection retires: a refusal of the store is said, the store taking it is not. */
class ProjectedFilmWritesSpec extends AnyFlatSpec with Matchers {
  private val loggerName = "test.projected-film-writes"
  private val at         = Instant.parse("2026-12-26T10:00:00Z")

  "A retirement" should "be said when the store refuses it, and not when it takes it" in {
    given LatestTitleYear = LatestTitleYear.at(at)
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer) {
      override def delete(id: FilmId): WriteOutcome = if (id == FilmId("nope")) WriteOutcome.Declined("held") else super.delete(id)
    }
    val cache  = HydratedMovieCache.over(repository)
    val writes = new ProjectedFilmWrites(cache, play.api.Logger(loggerName))
    def run(films: Seq[ProjectedFilm], retired: Seq[FilmId]): Seq[(String, String)] = tools.LogCapture.capture(loggerName, Some(Level.INFO))(
      { writes(films, retired, films.map(_.id).toSet, _ => None, _ => None, at); () }).map(e => (e.getLevel.toString, e.getFormattedMessage))
    run(Seq(ProjectedFilm(FilmId("f1"), 1L, "Dune", Some(2021), "dune|2021", MovieRecord(), Nil)), Nil) shouldBe Nil
    run(Nil, Seq(FilmId("f1"))) shouldBe Nil
    val refused = run(Nil, Seq(FilmId("nope")))
    refused.map(_._1) shouldBe Seq("WARN")
    refused.head._2 shouldBe "identity projection: retiring nope: Declined(held)"
  }
}
