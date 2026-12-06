package services.movies

import models.{FilmId, Multikino, MovieRecord, Showtime, Source, SourceData}
import modules.moviestore.{MongoMovies, MovieStoreSources}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.SpecClock.given

/**
 * `findManyChecked` held to `findByIdChecked` on every implementation: for each id, in the order asked, the batch
 * answers what the single read answers — the whole stitched row for a stored film, absent for a missing one — and an
 * empty batch reads nothing. The Mongo repository reads them with one `_id $in`; the in-memory store with the default.
 */
class MovieRepositoryFindManyContractSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val when = java.time.LocalDateTime.parse("2031-06-12T18:00")

  private def record(tmdbId: Int, url: String): MovieRecord =
    MovieRecord(tmdbId = Some(tmdbId), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("T"), filmUrl = Some(url), showtimes = Seq(Showtime(when, None)))))

  /** The one contract, asserted of whichever store it is handed. */
  private def assertFindManyContract(store: MovieRepository & KeyAddressedMovieWrites): Unit = {
    store.upsert("Anora", Some(2024), record(1064213, "https://mk/anora"))
    store.upsert("Flow", Some(2024), record(823219, "https://mk/flow"))
    val Seq(anora, flow) = store.findAll().sortBy(_.title).map(_.id)
    val missing = FilmId("__missing__")

    val many = store.findManyChecked(Seq(flow, missing, anora))

    many.map(_.answered.map(_.id)) shouldBe Seq(Some(flow), None, Some(anora))
    many(1) shouldBe a[tools.ReadOutcome.Absent]
    many(0).answered shouldBe store.findByIdChecked(flow).answered
    many(2).answered shouldBe store.findByIdChecked(anora).answered
    withClue("the stitched showtimes come back with the row: ") {
      many(2).answered.get.record.data(Multikino).showtimes.map(_.dateTime) shouldBe Seq(when)
    }
    store.findManyChecked(Seq.empty) shouldBe empty
  }

  "InMemoryMovieRepository.findManyChecked" should "answer each id as findByIdChecked does, in the order asked" in {
    assertFindManyContract(new InMemoryMovieRepository(normalizer = titleNormalizer))
  }

  "MongoMovieRepository.findManyChecked" should "answer each id as findByIdChecked does, in the order asked" in {
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "find-many-contract") { db =>
      assertFindManyContract(MongoMovies.repository(MovieStoreSources(Some(db), _root_.tools.SpecClock.Pinned,
        screenings = Some(new MongoScreeningsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)),
        slots = Some(new MongoSlotsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)),
        normalizer = titleNormalizer, stopwatch = _root_.tools.Stopwatch.System)))
    }
  }
}
