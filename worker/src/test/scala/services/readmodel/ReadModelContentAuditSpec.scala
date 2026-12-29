package services.readmodel

import java.util.concurrent.atomic.AtomicBoolean
import tools.SpecClock.given

import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.InMemoryMovieRepository
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime
import scala.util.Try
import tools.SpecCleanup.afterwards
import ratchets.testsupport.ThePoint.thePoint

/**
 * The content audit reads the STORE and compares it with a fresh projection of the source row —
 * the one comparison no id-level check and not even the projector's rolling content check makes,
 * since that one compares the source with the projector's own memo of what it wrote.
 *
 * Both historical ways a card went wrong-but-present are reproduced here, and the audit must see
 * each: the lost change event (Troy / 2046 / Glastonbury, 2026-08-29..09-08) and the swallowed
 * read-model write (fixed by dfaba5ba8, "Throw a failed read-model write instead of swallowing
 * it") — the second is the one the rolling content check is blind to.
 */
class ReadModelContentAuditSpec extends AnyFlatSpec with Matchers {

  private def at(d: String): Showtime = Showtime(LocalDateTime.parse(d), bookingUrl = Some("https://book"))

  private def record(rating: Double, showtimes: Seq[Showtime]): MovieRecord =
    MovieRecord(imdbRating = Some(rating), tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Foo"), releaseYear = Some(2024), filmUrl = Some("https://mk/foo"), showtimes = showtimes)))

  private def cardOf(repository: InMemoryMovieRepository): String =
    ReadModelProjection.filmIds(repository.findAll().find(_.title == "Foo").get, titleNormalizer).loneElementOf

  extension (ids: Seq[CardId]) private def loneElementOf: String = { ids should have size 1; ids.head.value }

  private def audit(card: String, repository: InMemoryMovieRepository, rm: ReadModelReader): Option[Seq[String]] =
    ReadModelContentAudit.differences(CardId(card), repository, rm, RatingGate.off)

  /** A store holding "Foo", an empty read model, and the projector between them. */
  private def fooStored(): (InMemoryMovieRepository, InMemoryReadModelRepository, ReadModelProjector) = {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val projector  = ReadModelProjector(repository, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    repository.upsert("Foo", Some(2024), record(8.0, Seq(at("2026-06-12T20:00"))))
    (repository, rm, projector)
  }

  "a card projected from its current row" should "match, whatever share card the projector gave it" in {
    val (repository, rm, projector) = fooStored()
    projector.onMovieUpsert(repository.findAll().head)
    val card = cardOf(repository)
    audit(card, repository, rm) shouldBe Some(Nil)

    // shareCard / shareCardPending are the projector's, filled from the disk: not a difference.
    rm.upsertMovie(rm.findAllMovies().head.copy(shareCard = Some("x.jpg?v=1"), shareCardPending = true))
    thePoint {
      audit(card, repository, rm) shouldBe Some(Nil)
    }
  }

  "a card the rating gate withheld" should "match when audited with the gate the projector ran" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val withholdAll = new models.RatingGate {
      def apply(stored: models.StoredMovieRecord, movie: ResolvedMovie) = models.RatingGate.withheld(movie)
      val version = 1
    }
    val projector  = ReadModelProjector(repository, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, ratingGate = withholdAll, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    repository.upsert("Foo", Some(2024), record(8.0, Seq(at("2026-06-12T20:00"))))
    projector.onMovieUpsert(repository.findAll().head)
    val card = cardOf(repository)
    ReadModelContentAudit.differences(CardId(card), repository, rm, withholdAll) shouldBe Some(Nil)
    audit(card, repository, rm).get should contain ("ratings")   // the ungated projection differs
  }

  "a lost change event" should "leave a stale card the audit names field by field, until the content check repairs it" in {
    val (repository, rm, first) = fooStored()
    first.onMovieUpsert(repository.findAll().head)
    // The source moves and no event is delivered; the stream then carries on with OTHER films —
    // the production shape (see ReadModelProjectorSpec), beyond the catch-up and the heal.
    repository.putEmbeddedOutOfBand("Foo", Some(2024), record(9.9, Seq(at("2026-07-20T18:00"))))
    repository.upsert("Bar", Some(2024), record(6.0, Seq(at("2026-06-14T20:00"))))
    val checker = ReadModelProjector(repository, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    val checkerBoot = new ReadModelBoot(checker, ReadModelProjectorFixtures.scheduler())
    afterwards(checkerBoot.stop()) {
      val checkerSweeper = ReadModelSweeper(checker.projection)
      checkerBoot.start(checkerSweeper)

      val card = cardOf(repository)
      val found = audit(card, repository, rm).get
      found should contain ("ratings")
      found.exists(_.endsWith(".showtimes")) shouldBe true

      (1 to 48).foreach(_ => checkerSweeper.pruneOrphans())   // the rolling content check, whole corpus
      audit(card, repository, rm) shouldBe Some(Nil)
    }
  }

  // THE CASE ONLY A READ OF THE STORE CAN SEE. Before dfaba5ba8 a failed read-model write was
  // swallowed: the projector remembered a document the store never took, and every later
  // projection — the rolling content check's included — compared the source with that memo, found
  // them equal, and wrote nothing. `swallow` below is that writer; `throwing` is today's.
  private class DroppingWriter(store: InMemoryReadModelRepository, throwing: Boolean) extends ReadModelWriter {
    val dropping = new AtomicBoolean(false)
    def enabled: Boolean = true
    def upsertMovie(m: ResolvedMovie): Unit =
      if !dropping.get then store.upsertMovie(m) else if throwing then throw new RuntimeException("write failed")
    def deleteMovie(id: CardId): Unit = store.deleteMovie(id)
    def upsertScreening(s: CityScreening): Unit =
      if !dropping.get then store.upsertScreening(s) else if throwing then throw new RuntimeException("write failed")
    def deleteScreening(id: ScreeningId): Unit = store.deleteScreening(id)
    def close(): Unit = ()
  }

  private def failedWriteThenSweeps(throwing: Boolean): Option[Seq[String]] = {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val writer     = new DroppingWriter(rm, throwing)
    val projector  = ReadModelProjector(repository, writer, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    val sweeper = ReadModelSweeper(projector.projection)
    repository.upsert("Foo", Some(2024), record(8.0, Seq(at("2026-06-12T20:00"))))
    projector.onMovieUpsert(repository.findAll().head)
    repository.upsert("Foo", Some(2024), record(9.9, Seq(at("2026-07-20T18:00"))))
    writer.dropping.set(true)
    Try(projector.onMovieUpsert(repository.findAll().find(_.title == "Foo").get))   // the write fails
    writer.dropping.set(false)
    (1 to 48).foreach(_ => sweeper.pruneOrphans())                                // a whole day of content checks
    val found = audit(cardOf(repository), repository, rm)
    found
  }

  "a read-model write that failed" should "be repaired by the content check once the failure is thrown (today)" in {
    failedWriteThenSweeps(throwing = true) shouldBe Some(Nil)
  }

  it should "be caught by the audit when it was swallowed (before dfaba5ba8) — the content check cannot see it" in {
    val found = failedWriteThenSweeps(throwing = false).get
    found should contain ("ratings")
    found.exists(_.endsWith(".showtimes")) shouldBe true
  }

  "a card whose row no longer projects it" should "not be judged — the prune and the heal own that" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    audit("gone|2024", repository, rm) shouldBe None
  }

  "a card whose stored read failed" should "not be judged — a failed read is not an empty card" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    ReadModelProjector(repository, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean).onMovieUpsert({
      repository.upsert("Foo", Some(2024), record(8.0, Seq(at("2026-06-12T20:00")))); repository.findAll().head })
    val blind = new InMemoryReadModelRepository { override def findCard(id: CardId): tools.ReadOutcome[StoredCard] = tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new RuntimeException("down"))) }
    audit(cardOf(repository), repository, blind) shouldBe None
  }

  "the comparison" should "name a missing and an unexpected screenings row" in {
    val movie = BareResolvedMovie.of("f1", "Foo", Some(2024))
    val row   = CityScreening(ScreeningId("f1|poznan|Muza"), CardId("f1"), CitySlug("poznan"), "Muza", None, Seq(at("2026-06-12T20:00")))
    val other = row.copy(_id = ScreeningId("f1|krakow|Kijow"), city = CitySlug("krakow"), cinema = "Kijow")
    ReadModelContentAudit.differences((movie, Seq(row)), (movie, Seq(other))) shouldBe
      Seq("screenings[f1|poznan|Muza] missing", "screenings[f1|krakow|Kijow] unexpected")
    ReadModelContentAudit.differences((movie, Seq(row)), (movie.copy(title = "Bar"), Seq(row.copy(filmUrl = Some("u"))))) shouldBe
      Seq("title", "screenings[f1|poznan|Muza].filmUrl")
  }
}
