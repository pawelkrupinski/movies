package services.identityprojection

import java.time.Instant

import models.{CacheKey, FilmId, MovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.evidence.LatestTitleYear
import services.identity.ProjectedFilm
import services.movies.{HydratedMovieCache, InMemoryMovieRepository, WriteOutcome}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** A film a projection retires: the store taking the delete takes it out of the cache; a store that refuses leaves it. */
class ProjectedFilmWritesSpec extends AnyFlatSpec with Matchers {
  private val at = Instant.parse("2026-12-26T10:00:00Z")

  private def film(id: String, title: String) = ProjectedFilm(FilmId(id), 1L, title, Some(2021), s"$id|2021", MovieRecord(), Nil)

  "A retirement" should "remove the film the store deletes, and keep the one the store refuses to" in {
    given LatestTitleYear = LatestTitleYear.at(at)
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer) {
      override def delete(id: FilmId): WriteOutcome = if id == FilmId("held") then WriteOutcome.Declined("held") else super.delete(id)
    }
    val cache  = HydratedMovieCache.over(repository)
    val writes = new ProjectedFilmWrites(cache, play.api.Logger("test.projected-film-writes"))
    val gone   = film("gone", "Dune")
    val held   = film("held", "Arrival")
    writes(Seq(gone, held), Nil, Set(gone.id, held.id), _ => None, _ => None, at)
    cache.get(CacheKey.stored(gone.title, gone.key)) should not be empty
    cache.get(CacheKey.stored(held.title, held.key)) should not be empty

    writes(Nil, Seq(gone.id, held.id), Set.empty, _ => None, _ => None, at)

    cache.get(CacheKey.stored(gone.title, gone.key)) shouldBe empty
    cache.get(CacheKey.stored(held.title, held.key)) should not be empty
  }
}
