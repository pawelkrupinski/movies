package services.readmodel

import models._
import services.movies.InMemoryMovieRepository
import tools.SpecClock.given
import tools.SpecCleanup.afterwards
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
    MovieRecord(imdbRating = rating, tmdbId = Some(TmdbId(tmdbId)), data = Map[Source, SourceData](Multikino -> slot(showtimes)))

  /** Foo, rated 8.0, showing at Multikino on the 12th. */
  protected def seedFoo(repository: InMemoryMovieRepository): Unit =
    repository.upsert("Foo", Some(2024), record(Some(8.0), Seq(at("2026-06-12T20:00"))))

  /** [[seedFoo]], and Bar (tmdbId 2, rated 7.0) showing at Multikino on the 13th. */
  protected def seedFooAndBar(repository: InMemoryMovieRepository): Unit = {
    seedFoo(repository)
    repository.upsert("Bar", Some(2024), record(Some(7.0), Seq(at("2026-06-13T20:00")), tmdbId = 2))
  }

  /** Foo (tmdbId 1) showing at Multikino on the 12th and listed at KinoMuranow, under `muranowTitle`, with `muranow` showtimes (none: a spent slot). */
  protected def fooAtMultikinoAnd(muranow: Seq[Showtime], muranowTitle: String = "Foo"): MovieRecord =
    MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      Multikino   -> SourceData(title = Some("Foo"), showtimes = Seq(at("2026-06-12T20:00"))),
      KinoMuranow -> SourceData(title = Some(muranowTitle), showtimes = muranow)))

  /** Foo (tmdbId 1) and Bar (tmdbId 2), each showing at Multikino on the 12th and, when `spentVenue` is given, listed there with no showtimes. */
  protected def seedFooAndBarShowingAtMultikino(repository: InMemoryMovieRepository, spentVenue: Option[Source] = None): Unit =
    Seq("Foo" -> 1, "Bar" -> 2).foreach { case (title, tmdbId) =>
      val spent = spentVenue.map(_ -> SourceData(title = Some(title), showtimes = Nil))
      repository.upsert(title, Some(2024), MovieRecord(tmdbId = Some(TmdbId(tmdbId)), data = Map[Source, SourceData](
        Multikino -> SourceData(title = Some(title), showtimes = Seq(at("2026-06-12T20:00")))) ++ spent))
    }

  /** A projector that has projected every row `repository` holds, and a sweeper over it that, at its stream barrier, applies the events in `queued`:
   *  the stream's apply thread, holding what it had queued when the sweep took the lock and running it once the lock is free. */
  protected final case class BehindSweep(projector: ReadModelProjector, sweeper: ReadModelSweeper,
                                         queued: scala.collection.mutable.Buffer[StoredMovieRecord])

  protected def streamBehindSweep(repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository,
                                  metrics: ReadModelProjectionMetrics): BehindSweep = {
    val queued    = scala.collection.mutable.Buffer.empty[StoredMovieRecord]
    val projector = projectorOver(repository, rm, metrics)
    val sweeper   = ReadModelSweeper(projector.projection, awaitStreamApplied = _ => queued.foreach(projector.onMovieUpsert))
    repository.findAll().foreach(projector.onMovieUpsert)
    BehindSweep(projector, sweeper, queued)
  }

  /** The last process's work: a projector over `repository` that has projected every row it holds into `rm`. */
  protected def projectEveryRow(repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository): ReadModelProjector = {
    val previous = projectorOver(repository, rm)
    repository.findAll().foreach(previous.onMovieUpsert)
    previous
  }

  /** The sweeper over `projector`'s projection. */
  protected def sweeperOf(projector: ReadModelProjector): ReadModelSweeper = ReadModelSweeper(projector.projection)

  /** `body` over a boot of a projector over `repository` and `rm` (counted into `metrics`), started on its sweeper and stopped after. */
  protected def whileBooted[A](repository: InMemoryMovieRepository, rm: InMemoryReadModelRepository, metrics: ReadModelProjectionMetrics)(
      body: ReadModelSweeper => A): A = {
    val projector = projectorOver(repository, rm, metrics)
    val boot      = new ReadModelBoot(projector, ReadModelProjectorFixtures.scheduler())
    val sweeper   = sweeperOf(projector)
    afterwards(boot.stop()) {
      boot.start(sweeper)
      body(sweeper)
    }
  }

  /** Foo (tmdbId 1) as each venue screens it, one showtime at the time given. */
  protected def fooAcross(venues: (Source, String)*): MovieRecord =
    MovieRecord(tmdbId = Some(TmdbId(1)), data = venues.map { case (cinema, showtime) =>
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
    ReadModelProjector(repository, rm, rm, metrics, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)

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
