package services.identity

import models.{FilmId, MovieRecord, StoredMovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** `StoredFilmRef.of`: a stored row's id and TMDB id, the one way a listing's previous film is named. */
class StoredFilmRefSpec extends AnyFlatSpec with Matchers {

  "of" should "name a stored row by its film id and its TMDB id" in {
    val row = StoredMovieRecord("Dune", Some(2021), MovieRecord(tmdbId = Some(TmdbId(438631))), FilmId("dune|2021"))
    thePoint {
      StoredFilmRef.of(row) shouldBe StoredFilmRef(FilmId("dune|2021"), Some(TmdbId(438631)))
    }
  }

  it should "carry no TMDB id for an unmatched row" in {
    val row = StoredMovieRecord("Dune", Some(2021), MovieRecord(), FilmId("dune|2021"))
    thePoint {
      StoredFilmRef.of(row).tmdbId shouldBe None
    }
  }
}
