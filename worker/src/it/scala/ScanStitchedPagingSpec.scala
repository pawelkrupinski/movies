package services.movies

import modules.moviestore.{MongoMovies, MovieStoreSources, MovieStoreTuning}
import tools.SpecTimeouts

import models.{Multikino, MovieRecord, Showtime, Source, SourceData}
import org.mongodb.scala.MongoDatabase
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Await
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.SpecClock.given

/**
 * `foreachRecord` promises its callers it never holds more than one page of the corpus.
 * That promise quietly died when the bulk of a row moved into the side collections:
 * `scanStitched` preloaded `screenings` AND `movie_slots` whole before paging `movies`, so
 * the scan's peak heap was the size of those collections (7.5 MB each on prod PL, more on
 * UK) regardless of the page size — on a worker with a 320 MB heap and an OOM history.
 *
 * The side rows are now fetched per page, for exactly that page's films. This pins it: the
 * whole-collection reads must not be used by a scan at all, and the batched read must be
 * called once per page.
 */
class ScanStitchedPagingSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val when = java.time.LocalDateTime.now().plusDays(2).withHour(18).withMinute(0).withSecond(0).withNano(0)

  /** The sentinels, as (title, year) — the pair both `upsert` and `delete` are addressed
   *  by, so the teardown cannot drift from what the setup wrote. */
  private val sentinels: Seq[(String, Option[Int])] = (1 to 5).map(n => (s"__scanpaging-$n", Some(1900 + n)))

  it should "page the side-collection reads instead of preloading them whole" in {
    // In a database of its own, dropped (and its client closed) even when a repository's
    // constructor throws — each opens a change-stream watcher, so construction can fail.
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "scan-stitched-paging") { db =>
      val screenings = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val realSlots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val slots      = new CountingSlotsRepository(realSlots)
      // batchSize 2 so a handful of sentinels spans several pages
      val repository = MongoMovies.repository(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(screenings),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        tuning = MovieStoreTuning(findAllBatchSize = 2))
      sentinels.zipWithIndex.foreach { case ((title, year), index) =>
        repository.upsert(title, year, MovieRecord(tmdbId = Some(6001 + index),
          data = Map[Source, SourceData](Multikino -> SourceData(
            title = Some(s"scan ${index + 1}"), showtimes = Seq(Showtime(when, None))))))
      }

      slots.reset()
      var seen = 0
      // Recognise the sentinels by tmdbId, not by the derived title: the title comes from
      // the stitched slot ("Scan 1"), not from the `_id` prefix, and tying the count to
      // either spelling makes this paging spec fail for a naming reason.
      val complete = repository.foreachRecord(r => if (r.record.tmdbId.exists(t => t > 6000 && t <= 6005)) seen += 1)

      complete shouldBe tools.ScanOutcome.Complete
      withClue("the scan preloaded a whole side collection: ")(slots.findAllCalls.get() shouldBe 0)
      withClue("the scan never used the batched per-page read: ")(slots.batchReadCalls.get() should be > 1)
      withClue(s"batched reads=${slots.batchReadCalls.get()} for a 2-row page size: ")(seen should be >= 5)

      // The delete cascade is asserted too. This spec once cleared up with a raw `deleteMany`
      // on `movies` alone, which cannot reach the side collections, and stranded `screenings`
      // and `movie_slots` rows keyed to films that no longer existed — a film the next scan's
      // UNION invents. The repository's own `delete` cascades (`screenings.deleteFilm` +
      // `slots.deleteFilm`); the database drop after this would hide it if it stopped.
      removeSentinels(repository)
      withClue("the spec stranded screenings orphans: ")(sentinelRows(db, "screenings") shouldBe 0)
      withClue("the spec stranded movie_slots orphans: ")(sentinelRows(db, "movie_slots") shouldBe 0)
      withClue("the spec stranded movies rows: ")(sentinelRows(db, "movies") shouldBe 0)
    }
  }

  it should "hand every film of a scan the same instant, room, format and URL prefix objects for equal values" in {
    // A scan holding the corpus (the boot's one read) decoded each showtime's afresh: worker-us held 1.2M
    // LocalDateTimes, each with its LocalDate and LocalTime, for a few thousand distinct instants.
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "scan-stitched-sharing") { db =>
      val screenings = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val repository = MongoMovies.repository(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(screenings),
          slots = Some(new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        tuning = MovieStoreTuning(findAllBatchSize = 2))
      sentinels.zipWithIndex.foreach { case ((title, year), index) =>
        repository.upsert(title, year, MovieRecord(tmdbId = Some(6001 + index),
          data = Map[Source, SourceData](Multikino -> SourceData(title = Some(s"scan ${index + 1}"),
            showtimes = Seq(Showtime(when, Some(s"https://book/order/s$index"), Some("Sala 1"), List("2D")),
              Showtime(when.plusHours(2), Some(s"https://book/order/t$index"), Some("Sala 1"), List("2D")))))))
      }
      val read = Seq.newBuilder[Showtime]
      repository.foreachRecord(r => if (r.record.tmdbId.exists(t => t > 6000 && t <= 6005)) read ++= r.record.data.values.flatMap(_.showtimes)) shouldBe tools.ScanOutcome.Complete
      val showtimes = read.result()
      showtimes should have size 10
      showtimes.map(_.bookingUrl).toSet should have size 10
      withClue("instants: ")(showtimes.map(s => System.identityHashCode(s.dateTime)).distinct should have size 2)
      withClue("row URL prefixes: ")(showtimes.flatMap(_.urlSplitPrefix).map(System.identityHashCode).distinct should have size 1)
      withClue("rooms: ")(showtimes.map(s => System.identityHashCode(s.room)).distinct should have size 1)
      withClue("formats: ")(showtimes.map(s => System.identityHashCode(s.format)).distinct should have size 1)
      removeSentinels(repository)
    }
  }

  private def removeSentinels(repository: MongoMovieRepository): Unit =
    sentinels.foreach { case (title, year) => repository.delete(title, year) }

  /** Rows this spec is responsible for, in any of the three collections. The side rows key
   *  on `<filmId>\u001f<cinema>`, so the film id is a PREFIX of their `_id` rather than the
   *  whole of it — one `^scanpaging` match covers all three. */
  private def sentinelRows(db: MongoDatabase, collection: String): Long =
    Await.result(db.getCollection(collection).countDocuments(Filters.regex("_id", "^scanpaging")).toFuture(), SpecTimeouts.Io)
}
