package services.movies

import java.util.concurrent.atomic.AtomicReference
import modules.moviestore.{MongoMovies, MovieStoreSources, MovieStoreTuning}
import tools.SpecTimeouts

import models.{CinemaMovie, Movie, Multikino, Showtime}
import org.mongodb.scala.{Document, SingleObservableFuture}
import org.mongodb.scala.model.{CreateCollectionOptions, Filters, ValidationOptions}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime
import scala.concurrent.Await
import tools.SpecClock.given

/**
 * The 2026-09-24 incident against REAL Mongo: a `movies` write that the server refuses must
 * be counted, rolled out of the cache, and retried by the next identical scrape — which then
 * lands it once the refusal clears.
 *
 * On the day, a codec bug made the upserts throw for ~6h; `MongoMovieRepository` logged a
 * WARN and returned `Unit`, the cache kept the unwritten row, and every later identical
 * scrape diffed as a no-op. Here the refusal is a collection validator no film document can
 * satisfy, toggled off with `collMod` — so the client, database and repository all stay
 * healthy and only the write fails, exactly as they did.
 *
 * In `services.movies` for the cache's package-private reads (`keyOf`, `get`).
 *
 * Requires MONGODB_URI; skips otherwise.
 */
class RepositoryWriteFailureIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val isolatedDb = tools.IsolatedMongoDatabase.open(mongoTarget, "repository-write-failure-spec")

  private val db = isolatedDb.database
  private def await[T](f: scala.concurrent.Future[T]): T = Await.result(f, SpecTimeouts.Io)

  await(db.createCollection(MovieRepository.Collection, CreateCollectionOptions().validationOptions(
    ValidationOptions().validator(Filters.exists("__no_movies_write_may_satisfy_this__")))).toFuture())

  private def acceptWrites(): Unit = {
    await(db.runCommand(Document("collMod" -> MovieRepository.Collection, "validator" -> Document())).toFuture()); ()
  }

  private class Recorder extends RepositoryWriteMetrics {
    val failures = new AtomicReference[Vector[(String, String, String)]](Vector.empty)
    def recordWriteFailed(collection: String, op: String, exception: String): Unit =
      failures.updateAndGet(_ :+ ((collection, op, exception))): Unit
  }
  private val Recording = new Recorder

  private val screenings = new MongoScreeningsRepository(Some(db), writeMetrics = Recording, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
  private val slots      = new MongoSlotsRepository(Some(db), writeMetrics = Recording, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
  private val repository = MongoMovies.watched(
    MovieStoreSources(
      Some(db),
      java.time.Clock.systemUTC(),
      normalizer = titleNormalizer,
      screenings = Some(screenings),
      slots = Some(slots),
      stopwatch = _root_.tools.Stopwatch.System),
    tuning = MovieStoreTuning(writeMetrics = Recording))

  override protected def afterAll(): Unit = {
    repository.close()
    isolatedDb.drop()
    super.afterAll()
  }

  private val title   = "__repository-write-failure-sentinel__"
  private val listing = CinemaMovie(movie = Movie(title, releaseYear = Some(2026)), cinema = Multikino,
    posterUrl = None, filmUrl = None, synopsis = None, cast = Nil, director = Nil,
    showtimes = Seq(Showtime(LocalDateTime.now().plusDays(1).withHour(20).withMinute(0).withSecond(0).withNano(0), None)))

  /** The film as the projection writes it: the venue's slot, its showtime on it. */
  private val landed = models.MovieRecord(data = Map[models.Source, models.SourceData](
    Multikino -> models.SourceData(title = Some(title), releaseYear = Some(2026), showtimes = listing.showtimes)))

  private def moviesDocuments: Long =
    await(db.getCollection(MovieRepository.Collection).countDocuments().toFuture())

  private def refuseWrites(): Unit = {
    await(db.runCommand(Document("collMod" -> MovieRepository.Collection,
      "validator" -> Filters.exists("__no_movies_write_may_satisfy_this__").toBsonDocument)).toFuture()); ()
  }

  "an update of a film whose movies write Mongo refuses" should "be counted, rolled back in the cache, and land on the next identical update" in {
    acceptWrites()
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)
    val key   = cache.keyOf(title, Some(2026))
    ProjectedRows.write(cache, key, landed) shouldBe WriteOutcome.Written
    moviesDocuments shouldBe 1L
    refuseWrites()

    cache.putIfPresent(key, _.copy(imdbRating = Some(7.5))) shouldBe false

    Recording.failures.get.map(f => f._1 -> f._3) shouldBe Vector(MovieRepository.Collection -> "MongoWriteException")
    withClue("the update Mongo refused must not stay resident -- the next one would diff as a no-op: ")(
      cache.get(key).flatMap(_.imdbRating) shouldBe None)

    acceptWrites()
    cache.putIfPresent(key, _.copy(imdbRating = Some(7.5))) shouldBe true

    withClue("the identical update must be retried: ")(repository.findAll().flatMap(_.record.imdbRating) shouldBe Seq(7.5))
    Recording.failures.get should have size 1
  }

  // The side collections' bulk deletes (the stranded-row and retired-venue sweeps) answered a
  // failure with "0 rows" and a WARN, and nothing counted it. A VIEW under the collection's
  // name is a namespace Mongo refuses to delete from, with everything else healthy.
  "a side collection's bulk delete that Mongo refuses" should "be counted, and report no rows removed" in {
    val isolatedViewDb = tools.IsolatedMongoDatabase.open(mongoTarget, "repository-delete-failure-spec")
    val viewDb = isolatedViewDb.database
    try {
      await(viewDb.createCollection("backing").toFuture())
      await(viewDb.createView(SlotsRepository.Collection, "backing", Seq.empty).toFuture())
      await(viewDb.createView(ScreeningsRepository.Collection, "backing", Seq.empty).toFuture())
      val metrics = new Recorder
      val viewSlots      = new MongoSlotsRepository(Some(viewDb), writeMetrics = metrics, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val viewScreenings = new MongoScreeningsRepository(Some(viewDb), writeMetrics = metrics, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)

      viewSlots.deleteRows(Set("__repository-delete-failure-sentinel__␟Multikino")) shouldBe 0L
      viewSlots.deleteFilms(Set("__repository-delete-failure-sentinel__")) shouldBe 0L
      viewScreenings.deleteRows(Set("__repository-delete-failure-sentinel__␟Multikino")) shouldBe 0L
      viewScreenings.deleteFilms(Set("__repository-delete-failure-sentinel__")) shouldBe 0L

      metrics.failures.get.map(f => f._1 -> f._2) shouldBe Vector(
        SlotsRepository.Collection -> "deleteRows", SlotsRepository.Collection -> "deleteFilms",
        ScreeningsRepository.Collection -> "deleteRows", ScreeningsRepository.Collection -> "deleteFilms")
    } finally isolatedViewDb.drop()
  }
}
