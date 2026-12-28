package services.movies

import tools.SpecClock.given

import models.{CinemaCityWroclavia, ImdbId, MovieRecord, Showtime, Source, SourceData, TmdbId}
import org.scalatest.LoneElement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/**
 * `MovieListingReader` is the corpus-LISTING read: every field the /debug table
 * row renders (per-cinema metadata + counts) but with the heavy per-cinema
 * `showtimes` dropped — they're ~58% of the corpus bytes (measured on prod) and
 * the table never renders them (they're fetched per-row on expand). Its
 * `stripping` reader strips in-process via `StoredMovieRecord.withoutShowtimes`, keeping the
 * in-memory store's listing view identical to the Mongo one (which strips
 * server-side). `findAll` still carries showtimes — the strip is listing-only.
 */
class MovieRepositoryListingSpec extends AnyFlatSpec with Matchers with LoneElement {

  private val withShowtimes = MovieRecord(
    imdbId = Some(ImdbId("tt0000001")),
    tmdbId = Some(TmdbId(42)),
    data = Map[Source, SourceData](CinemaCityWroclavia -> SourceData(
      title     = Some("Belle"),
      showtimes = Seq(
        Showtime(LocalDateTime.of(2026, 6, 1, 18, 30), Some("https://book/1")),
        Showtime(LocalDateTime.of(2026, 6, 1, 21, 0),  Some("https://book/2"))))))

  private def repo = new InMemoryMovieRepository(Seq(("Belle", Some(2021), withShowtimes)), normalizer = SingleCountryNormalizer.titleNormalizer)

  "findAllForListing" should "drop per-cinema showtimes but keep all the metadata the table renders" in {
    val row = MovieListingReader.stripping(repo).findAllForListing().loneElement.record
    row.cinemaData(CinemaCityWroclavia).showtimes shouldBe empty       // the heavy part is gone…
    row.cinemaData(CinemaCityWroclavia).title shouldBe Some("Belle")   // …but the per-cinema title stays
    row.cinemaData should have size 1                                  // the cinema count the table shows
    row.imdbId shouldBe Some(ImdbId("tt0000001"))
    row.tmdbId shouldBe Some(TmdbId(42))
  }

  it should "leave findAll's showtimes intact — the strip is listing-only" in {
    repo.findAll().loneElement.record.cinemaData(CinemaCityWroclavia).showtimes should have size 2
  }

  "StoredMovieRecord.withoutShowtimes" should "clear showtimes on every source while preserving the rest" in {
    val before = repo.findAll().loneElement
    val after  = before.withoutShowtimes
    after.record.data(CinemaCityWroclavia).showtimes shouldBe empty
    after.record.data(CinemaCityWroclavia).title shouldBe Some("Belle")
    after.title shouldBe before.title
    after.record.copy(data = Map.empty) shouldBe before.record.copy(data = Map.empty) // nothing else touched
  }
}
