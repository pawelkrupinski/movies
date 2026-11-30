package integration

import models.StoredMovieRecord

import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{MovieRecord, Multikino, Showtime, Source, SourceData}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import modules.moviestore.{MongoMovies, MovieStoreSources}
import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
import services.readmodel.MongoReadModelRepository
import tools.IsolatedMongoDatabase

import java.time.LocalDateTime
import tools.SpecClock.given

/**
 * That `scripts.BackfillReadModel`, which PRUNES the read model, reads the corpus the
 * way the serving path does.
 *
 * On 2026-08-10 it did not. Showtimes live in `screenings` and slots in `movie_slots`;
 * `MongoMovieRepository` stitches them back only when handed the repositories that own
 * them, and the script constructed one with neither. Every row came back showtime-less,
 * the projection emitted no screenings, and the prune deleted the live `web_screenings`
 * — Poznań dropped from 209 films to 28. Every unit spec stayed green throughout,
 * because they drive `run` with an in-memory repository that has no side collections to
 * forget.
 *
 * So this asserts through the SEAM THAT BROKE — `BackfillReadModel.corpusReader`, the
 * one construction `main` also uses — rather than restating the wiring here, which would
 * pass just as happily while `main` read unstitched. Same reasoning as
 * `ConvergenceStorageIntegrationSpec`. Needs a real Mongo because the failure lives
 * entirely in the storage split: in memory there is nothing to stitch.
 *
 * Requires MONGODB_URI; skips otherwise. Runs in a database of its own, dropped in
 * `afterAll`, so no co-running suite's rows or cleanup can reach it.
 */
class BackfillReadModelStitchIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val isolated = IsolatedMongoDatabase.open(mongoTarget, "backfill-readmodel-stitch")
  private val db       = isolated.database

  private val Title = "Backfill Stitch Probe"
  private val Year  = Some(1904)
  private val id    = StoredMovieRecord.keyFor(Title, Year, titleNormalizer)

  private val screeningsRepository = new MongoScreeningsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)
  private val slotsRepository      = new MongoSlotsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)
  // The film is written through a fully-split repository, so its showtimes land in
  // `screenings` and its slot in `movie_slots` — the shape every prod film has.
  private val writer = MongoMovies.repository(
    MovieStoreSources(
      Some(db),
      _root_.tools.SpecClock.Pinned,
      screenings = Some(screeningsRepository),
      slots = Some(slotsRepository),
      normalizer = titleNormalizer,
      stopwatch = _root_.tools.Stopwatch.System))
  private val readModel = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  override protected def afterAll(): Unit =
    try { readModel.close(); writer.close(); isolated.drop() } finally super.afterAll()

  private val record = MovieRecord(imdbId = Some("tt0000904"), data = Map[Source, SourceData](
    Multikino -> SourceData(title = Some(Title), releaseYear = Year,
      showtimes = Seq(Showtime(LocalDateTime.of(2026, 6, 12, 20, 0), bookingUrl = Some("https://book"))))
  ))

  "the corpus reader BackfillReadModel prunes against" should "carry showtimes stitched from the side collections" in {
    writer.upsert(Title, Year, record)
    withClue("premise — the film must be split for this to test anything: ") {
      screeningsRepository.findForFilm(id) should not be empty
    }

    val stitched = scripts.BackfillReadModel.corpusReader(db).findAll()
      .find(r => r.id.value == id)

    withClue(s"the reader `main` uses returned: ${stitched.map(_.record.data.view.mapValues(_.showtimes.size).toMap)}\n") {
      stitched.map(_.record.cinemaShowings.flatMap(_._2.showtimes)).getOrElse(Nil) should not be empty
    }
  }

  it should "keep a live screening a full run rewrites, rather than pruning it" in {
    writer.upsert(Title, Year, record)
    val reader = scripts.BackfillReadModel.corpusReader(db)

    scripts.BackfillReadModel.run(reader, readModel)
    val afterFirst = readModel.findAllScreenings().filter(_.filmId == id).map(_._id).toSet
    withClue("a stitched run must project this film's screening at all: ")(afterFirst should not be empty)

    // The run that wiped prod was the SECOND kind of run: one over a corpus whose
    // screenings the read model already holds. It must converge, not delete.
    scripts.BackfillReadModel.run(reader, readModel)

    readModel.findAllScreenings().filter(_.filmId == id).map(_._id).toSet shouldBe afterFirst
  }
}
