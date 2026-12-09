package services.readmodel

import models._
import services.movies.InMemoryMovieRepository
import tools.SpecClock.given
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime

/** The film "Foo" the projector and sweeper specs project, and the projector they drive it through. */
trait ReadModelProjectorFixtures {

  protected def at(d: String): Showtime = Showtime(LocalDateTime.parse(d), bookingUrl = Some("https://book"))

  protected val fid = s"${titleNormalizer.sanitize("Foo")}|2024"

  protected def slot(showtimes: Seq[Showtime]) =
    SourceData(title = Some("Foo"), releaseYear = Some(2024), filmUrl = Some("https://mk/foo"), showtimes = showtimes)

  protected def venueSlot(title: String, showtimes: Seq[Showtime], url: String = "https://x/foo") =
    SourceData(title = Some(title), releaseYear = Some(2024), filmUrl = Some(url), showtimes = showtimes)

  // tmdbId set → `readyToProject` (TMDB concluded); the projector only
  // publishes rows whose enrichment has settled.
  // One tmdbId per FILM, as the repository's unique index holds it: a spec seeding a second
  // film passes its own.
  protected def record(rating: Option[Double], showtimes: Seq[Showtime], tmdbId: Int = 1): MovieRecord =
    MovieRecord(imdbRating = rating, tmdbId = Some(tmdbId), data = Map[Source, SourceData](Multikino -> slot(showtimes)))

  /** Foo, rated 8.0, showing at Multikino on the 12th. */
  protected def seedFoo(repository: InMemoryMovieRepository): Unit =
    repository.upsert("Foo", Some(2024), record(Some(8.0), Seq(at("2026-06-12T20:00"))))

  /** [[seedFoo]], and Bar (tmdbId 2, rated 7.0) showing at Multikino on the 13th. */
  protected def seedFooAndBar(repository: InMemoryMovieRepository): Unit = {
    seedFoo(repository)
    repository.upsert("Bar", Some(2024), record(Some(7.0), Seq(at("2026-06-13T20:00")), tmdbId = 2))
  }

  /** The sweeper over `projector`'s projection. */
  protected def sweeperOf(projector: ReadModelProjector): ReadModelSweeper = ReadModelSweeper(projector.projection)

  /** Foo (tmdbId 1) as each venue screens it, one showtime at the time given. */
  protected def fooAcross(venues: (Source, String)*): MovieRecord =
    MovieRecord(tmdbId = Some(1), data = venues.map { case (cinema, showtime) =>
      cinema -> SourceData(title = Some("Foo"), showtimes = Seq(at(showtime))) }.toMap)

  /** A clock at which the rolling content check's next sweeps start on the slice AFTER `row`'s.
   *  The slice a sweep checks is numbered by the clock, so a spec counting projections across a
   *  few sweeps otherwise also counts the content check re-projecting its row — in the one or two
   *  half-hours a day that slice comes up, and nowhere else. */
  protected def clockSkippingSliceOf(id: FilmId): java.time.Clock =
    java.time.Clock.fixed(java.time.Instant.ofEpochSecond(1800L * (SweptProjection.contentSliceOf(id) + 1)),
                          java.time.ZoneOffset.UTC)

  /** The clock these specs' projectors run on unless a case pins its own: the rolling content
   *  check's next sweeps start on the slice after Foo's, so a case counting projections across a
   *  few sweeps never also counts the check re-projecting its row. */
  protected val specClock = clockSkippingSliceOf(FilmId(fid))

  /** A projector writing `rm` from `repository`, on the specs' frozen stopwatch and clock unless a case pins its own. */
  protected def projectorOver(repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository,
                              metrics: ReadModelProjectionMetrics = ReadModelProjectionMetrics.noop,
                              clock: java.time.Clock = specClock): ReadModelProjector =
    ReadModelProjector(repository, rm, rm, metrics, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock)

  protected def fixture(): (ReadModelProjector, InMemoryMovieRepository, InMemoryReadModelRepository) = {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm   = new InMemoryReadModelRepository()
    (projectorOver(repository, rm), repository, rm)
  }

  /** What a sweep spec drives: the repository, the read model and its metrics, and the sweeper over their projector. */
  protected final case class Swept(repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository,
                                   metrics: RecordingReadModelProjectionMetrics, projector: ReadModelProjector,
                                   sweeper: ReadModelSweeper)

  /** A sweeper over `repository` (on its own `clock`, when a case moves time) and a fresh or given read model, metered. */
  protected def sweptOver(repository: InMemoryMovieRepository = new InMemoryMovieRepository(normalizer = titleNormalizer),
                          rm: InMemoryReadModelRepository = new InMemoryReadModelRepository()): Swept = {
    val metrics = new RecordingReadModelProjectionMetrics()
    val projector = projectorOver(repository, rm, metrics)
    Swept(repository, rm, metrics, projector, ReadModelSweeper(projector.projection))
  }

  /** A clock the catch-up specs move, and a repository stamping its writes by it. */
  protected def movableClock(): _root_.tools.MutableClock = new _root_.tools.MutableClock(java.time.Instant.parse("2026-09-07T10:00:00Z"))

  protected def repositoryOn(clock: java.time.Clock): InMemoryMovieRepository = new InMemoryMovieRepository(clock = clock, normalizer = titleNormalizer)
}

object ReadModelProjectorFixtures {
  /** A projector's own thread, as the worker's composition root gives it one (`readModelScheduler`). */
  def scheduler(): java.util.concurrent.ScheduledExecutorService = tools.ThreadPools.Unmanaged.scheduler("read-model-projector")
}
