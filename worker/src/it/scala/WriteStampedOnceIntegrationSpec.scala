package integration

import java.time.{Duration, Instant, LocalDateTime}

import models.{KinoMuranow, MovieRecord, Multikino, Showtime, Source, SourceData}
import modules.moviestore.{MongoMovies, MovieStoreSources}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
import tools.SpecClock.given

/**
 * One write of a film is one unit of work (CLAUDE.md, "Read once"): the clock is read once at its start and every
 * row it lands in `movie_slots` and `screenings` carries that instant. The clock here moves a second on every read,
 * so a write that read it again for a later row would stamp its rows apart.
 *
 * Requires MONGODB_URI; skips without one.
 */
class WriteStampedOnceIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val isolatedDb = tools.IsolatedMongoDatabase.open(mongoTarget, "write-stamped-once-spec")
  private val db         = isolatedDb.database
  override protected def afterAll(): Unit = { isolatedDb.drop(); super.afterAll() }

  private val clock      = new tools.MutableClock(Instant.parse("2026-09-07T10:00:00Z")).movingEachReadBy(Duration.ofSeconds(1))
  private val screenings = new MongoScreeningsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
  private val slots      = new MongoSlotsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
  private val repository = MongoMovies.repository(
    MovieStoreSources(Some(db), clock, screenings = Some(screenings), slots = Some(slots), normalizer = titleNormalizer,
      stopwatch = _root_.tools.Stopwatch.System))

  private val title = "__write-stamped-once-sentinel__"
  private val year  = Some(2026)
  private val when  = LocalDateTime.of(2026, 10, 1, 20, 0)

  private def screened = SourceData(title = Some(title), showtimes = Seq(Showtime(when, None)))

  private def rowStamps: Seq[(String, Instant)] =
    screenings.rowWrittenAtChecked().required.toSeq ++ slots.rowWrittenAtChecked().required.toSeq

  "MovieRepository.upsert" should "stamp every side row of one write with one instant" in {
    repository.upsert(title, year, MovieRecord(tmdbId = Some(4243), data = Map[Source, SourceData](Multikino -> screened, KinoMuranow -> screened))) shouldBe services.movies.WriteOutcome.Written

    rowStamps should have size 4
    rowStamps.map((_, at) => at).toSet should have size 1
  }

  "MovieRepository.updateIfPresent" should "stamp every side row of one update with one instant" in {
    val before  = MovieRecord(tmdbId = Some(4243), data = Map[Source, SourceData](Multikino -> screened, KinoMuranow -> screened))
    val written = rowStamps.toSet
    val moved   = SourceData(title = Some(title), showtimes = Seq(Showtime(when.plusHours(3), None)), synopsis = Some("moved"))

    repository.updateIfPresent(title, year, before, before.copy(data = before.data.updated(Multikino, moved))) shouldBe true

    val rewritten = rowStamps.filterNot(written)
    rewritten should have size 2   // the slot's row and its screenings row
    rewritten.map((_, at) => at).toSet should have size 1
  }
}
