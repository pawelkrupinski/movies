package services.readmodel

import ch.qos.logback.classic.Level
import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryMovieRepository, RemovalAudit, VenueSlots, VenueVerdict}
import services.movies.ChangeStreamMetrics.VenueDecline
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.LogCapture
import tools.SpecClock.given
import tools.ThePoint.thePoint

import java.time.Instant
import scala.concurrent.duration.*

/** What the projector, its card store and its memo keep in step with the read model: the metering of each write, the
 *  removal audit's lines, the first-publish gate told of each card written, the memo's notes of a row. */
class ReadModelProjectorBookkeepingSpec extends AnyFlatSpec with Matchers with ReadModelProjectorFixtures {
  import ReadModelProjectionMetrics.{Op, Target}

  private val T0 = Instant.parse("2026-06-01T10:00:00Z")

  private def foo(rating: Option[Double] = Some(8.0), showtimes: Seq[Showtime] = Seq(at("2026-06-12T20:00"))): MovieRecord =
    record(rating, showtimes)

  /** A projector over an in-memory pair with its metrics recorded, Foo projected and the metering since cleared. */
  private final class Projected(rating: Option[Double] = Some(8.0), showtimes: Seq[Showtime] = Seq(at("2026-06-12T20:00"))) {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val metrics    = new RecordingReadModelProjectionMetrics()
    val projector  = projectorOver(repository, rm, metrics)
    repository.upsert("Foo", Some(2024), foo(rating, showtimes))
    projector.onMovieUpsert(repository.findAll().head)
    metrics.writes.clear()
    def row: StoredMovieRecord = repository.findAll().head
    val card: CardId = rm.findAllMovies().head._id
  }

  "removing a card" should "meter the card and each screenings row it took with it" in {
    val p = new Projected()
    p.projector.cardStore.remove(p.card, audit = "spec")
    p.metrics.writes.toMap shouldBe Map((Target.Movie, Op.Delete) -> 1, (Target.Screening, Op.Delete) -> 1)
  }

  it should "meter the card alone when it had no screenings" in {
    val p = new Projected(showtimes = Nil)
    p.rm.findAllScreenings() shouldBe empty
    p.projector.cardStore.remove(p.card, audit = "spec")
    p.metrics.writes.toMap shouldBe Map((Target.Movie, Op.Delete) -> 1)
  }

  it should "say on the removal audit which path removed it, for a row deleted from the source" in {
    val p = new Projected()
    val lines = LogCapture.thisThread(RemovalAudit.LoggerName, Some(Level.INFO)) {
      p.projector.onMovieDelete(p.row.id)
    }.map(_.getFormattedMessage)
    lines.filter(_.contains("card removed")) shouldBe Seq(
      s"[read-model] card removed: filmId=${p.card} screenings=1 reason=stream-${ReadModelProjectionMetrics.RetireReason.RowDeleted}")
    p.metrics.retired.toSeq shouldBe Seq(ReadModelProjectionMetrics.RetireReason.RowDeleted)
  }

  "a card whose screenings were trimmed" should "be said so on the removal audit, and a card rewritten as it was should say nothing" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val projector  = projectorOver(repository, rm)
    repository.upsert("Foo", Some(2024), fooAtMultikinoAnd(Seq(at("2026-06-12T21:00"))))
    projector.onMovieUpsert(repository.findAll().head)
    rm.findAllScreenings() should have size 2
    val trimmed = LogCapture.thisThread(RemovalAudit.LoggerName, Some(Level.DEBUG)) {
      repository.upsert("Foo", Some(2024), MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
        Multikino -> SourceData(title = Some("Foo"), showtimes = Seq(at("2026-06-12T20:00"))))))
      projector.onMovieUpsert(repository.findAll().head)
    }.map(_.getFormattedMessage)
    rm.findAllScreenings() should have size 1
    val card = rm.findAllMovies().head._id
    val unchanged = LogCapture.thisThread(RemovalAudit.LoggerName, Some(Level.DEBUG)) {
      projector.onMovieUpsert(repository.findAll().head)
    }.map(_.getFormattedMessage)
    thePoint {
      trimmed.filter(_.contains("screenings")) shouldBe Seq(s"[read-model.diff] screenings trimmed: filmId=$card slots=1 reason=reproject-trim")
      unchanged shouldBe empty
    }
  }

  // The first-publish gate is told of each card written: whether it screens decides which of its two calls.
  private final class Gated(showtimes: Seq[Showtime], shareCardExists: Boolean = true) {
    val ledger     = new ScriptedShareCardLedger
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val clock      = new tools.MutableClock(T0)
    val projector  = ReadModelProjector(repository, rm, rm, shareCardGate = new ShareCardGate(ledger, settings.ShareCardFirstHold(2.minutes)),
                                        stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    repository.upsert("Foo", Some(2024), foo(showtimes = showtimes))
    val id: CardId = ReadModelProjection.filmId(repository.findAll().head)
    if (shareCardExists) ledger.cards = Map(id -> "card.jpg")   // its share card exists: published at once
    projector.onMovieUpsert(repository.findAll().head)
    def written: Seq[CardId] = rm.findAllMovies().map(_._id)
  }

  "a card written" should "tell the gate it screens when it has a screening" in {
    val g = new Gated(Seq(at("2026-06-12T20:00")))
    g.written shouldBe Seq(g.id)
    g.ledger.projected.toSeq shouldBe Seq(g.id)
    g.ledger.unscreened shouldBe empty
    g.projector.onMovieUpsert(g.repository.findAll().head)                 // projected again as it was: nothing written, the gate not told
    g.ledger.projected.toSeq shouldBe Seq(g.id)
  }

  it should "tell the gate it screens nowhere when it has none" in {
    val g = new Gated(Nil)
    g.written shouldBe Seq(g.id)
    g.ledger.unscreened.toSeq shouldBe Seq(g.id)
  }

  "a card rewritten" should "be remembered as written, and the gate told only when its document moved" in {
    val g = new Gated(Seq(at("2026-06-12T20:00")))
    val store = g.projector.cardStore
    val changed = g.rm.findAllMovies().head.copy(title = "Foo, again")
    g.ledger.projected.clear()
    store.rewrite(changed) shouldBe true
    g.ledger.projected.toSeq shouldBe Seq(g.id)
    store.rewrite(changed) shouldBe false
    thePoint {
      g.ledger.projected.toSeq shouldBe Seq(g.id)
      g.ledger.unscreened shouldBe empty
    }
  }

  "the projector's memo of a row's cards" should "keep what it first noted, and take what a projection records" in {
    val (projector, _, _) = fixture()
    val row = FilmId("row|2024")
    val (first, second) = (Set(CardId("row|2024")), Set(CardId("row|2024|alt")))
    projector.projection.noteRowCards(row, first)
    projector.projection.noteRowCards(row, second)
    projector.memo.lastCardsByRow.get(row) shouldBe Some(first)
    projector.projection.recordRowCards(row, second)
    projector.memo.lastCardsByRow.get(row) shouldBe Some(second)
  }

  "a projector" should "be enabled only when its writer and its repository both are" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new InMemoryReadModelRepository()
    val off = new ReadModelWriter {
      def enabled: Boolean = false
      def upsertMovie(m: ResolvedMovie): Unit = rm.upsertMovie(m)
      def deleteMovie(id: CardId): Unit = rm.deleteMovie(id)
      def upsertScreening(s: CityScreening): Unit = rm.upsertScreening(s)
      def deleteScreening(id: ScreeningId): Unit = rm.deleteScreening(id)
      def close(): Unit = rm.close()
    }
    val projector = ReadModelProjector(repository, off, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = specClock,
                                       cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    thePoint {
      projector.enabled shouldBe false
      projectorOver(repository, rm).enabled shouldBe true
    }
  }

  // A card still held for its share card is published by the next change to ANY row, not only by the hold's own task.
  private final class HeldBehindAnother {
    val g = new Gated(Seq(at("2026-06-12T20:00")))
    g.repository.upsert("Bar", Some(2024), record(Some(7.0), Seq(at("2026-06-13T20:00")), tmdbId = 2))
    g.projector.onMovieUpsert(g.repository.findAll().find(_.id.value.startsWith(titleNormalizer.sanitize("Bar"))).get)   // Bar: held, no card yet
    g.clock.setTo(T0.plusSeconds(121))                                                                                    // its hold has run out
    def barPublished: Boolean = g.rm.findAllMovies().exists(_._id.value.startsWith(titleNormalizer.sanitize("Bar")))
  }

  "a change applied" should "publish the card whose first-publish hold has run out, as a row's change" in {
    val h = new HeldBehindAnother
    h.barPublished shouldBe false
    h.g.repository.upsert("Foo", Some(2024), foo(rating = Some(8.5)))
    h.g.projector.onMovieUpsert(h.g.repository.findAll().find(_.id.value.startsWith(titleNormalizer.sanitize("Foo"))).get)
    h.barPublished shouldBe true
  }

  it should "publish it as a venue-only change too" in {
    val h = new HeldBehindAnother
    h.barPublished shouldBe false
    val row = h.g.repository.findAll().find(_.id.value.startsWith(titleNormalizer.sanitize("Foo"))).get
    val venues = row.record.data.toSeq.collect { case (s @ CinemaShowing(cinema, _), slot) => cinema -> (s -> slot) }.groupMap(_._1)(_._2)
    h.g.projector.onVenueSlots(VenueSlots(row.id, venues)) shouldBe VenueVerdict.Applied
    h.barPublished shouldBe true
  }

  "releasing the holds that ran out" should "say how many rows it could not read, and which" in {
    val unreadable = new services.movies.UnreadableByIdMovieRepository(titleNormalizer = titleNormalizer)
    unreadable.failing.set(false)
    val ledger = new ScriptedShareCardLedger
    val rm     = new InMemoryReadModelRepository()
    val clock  = new tools.MutableClock(T0)
    val projector = ReadModelProjector(unreadable, rm, rm, shareCardGate = new ShareCardGate(ledger, settings.ShareCardFirstHold(2.minutes)),
                                       stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    unreadable.upsert("Foo", Some(2024), foo())
    projector.onMovieUpsert(unreadable.findAll().head)
    clock.setTo(T0.plusSeconds(120))
    unreadable.failing.set(true)
    val thrown = the[IllegalStateException] thrownBy projector.releaseExpiredHolds()
    thrown.getMessage shouldBe s"could not read 1 held row(s) to publish (${FilmId(fid)}); holds kept"
  }

  it should "list the rows it could not read, up to five" in {
    val unreadable = new services.movies.UnreadableByIdMovieRepository(titleNormalizer = titleNormalizer)
    unreadable.failing.set(false)
    val rm     = new InMemoryReadModelRepository()
    val clock  = new tools.MutableClock(T0)
    val projector = ReadModelProjector(unreadable, rm, rm, shareCardGate = new ShareCardGate(new ScriptedShareCardLedger, settings.ShareCardFirstHold(2.minutes)),
                                       stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    (1 to 7).foreach(n => unreadable.upsert(s"Film $n", Some(2024), record(Some(8.0), Seq(at("2026-06-12T20:00")), tmdbId = n)))
    unreadable.findAll().foreach(projector.onMovieUpsert)
    clock.setTo(T0.plusSeconds(120))
    unreadable.failing.set(true)
    val message = (the[IllegalStateException] thrownBy projector.releaseExpiredHolds()).getMessage
    message should fullyMatch regex """could not read 7 held row\(s\) to publish \((film\d\|2024, ){4}film\d\|2024\); holds kept"""
  }

  it should "drop the hold on a row that is gone, and not fail" in {
    val g = new Gated(Seq(at("2026-06-12T20:00")), shareCardExists = false)
    g.projector.heldCards shouldBe Set(g.id)
    g.clock.setTo(T0.plusSeconds(121))
    g.repository.delete("Foo", Some(2024))
    g.projector.releaseExpiredHolds()
    g.projector.heldCards shouldBe empty
  }

  "releasing a share-card hold" should "publish the held card now, marked pending, and leave a card not held alone" in {
    val g = new Gated(Seq(at("2026-06-12T20:00")), shareCardExists = false)
    g.written shouldBe empty
    g.projector.releaseShareCardHold(CardId("someone|else"))
    g.written shouldBe empty
    g.projector.releaseShareCardHold(g.id)
    g.written shouldBe Seq(g.id)
    g.rm.findAllMovies().head.shareCardPending shouldBe true
    g.projector.heldCards shouldBe empty
  }

  "a card's rewrite from a row read without showtimes" should "rewrite the card the read model serves that came out different, and no other" in {
    val p = new Projected(rating = Some(8.0))
    p.repository.upsert("Foo", Some(2024), foo(rating = Some(9.0)))
    val partition = p.projector.projection.partition(p.row)
    p.projector.projection.projectCards(partition) shouldBe 1
    p.rm.findAllMovies().head.weightedRating shouldBe 9.0
    p.projector.projection.projectCards(partition) shouldBe 0                 // written already: nothing differs
  }

  it should "leave a card this process has not written, and a row that is not ready" in {
    val fresh = new Projected(rating = Some(8.0))
    fresh.projector.memo.lastMovie.clear()                                       // the card is not one this process remembers writing
    fresh.repository.upsert("Foo", Some(2024), foo(rating = Some(9.0)))
    fresh.projector.projection.projectCards(fresh.projector.projection.partition(fresh.row)) shouldBe 0
    fresh.rm.findAllMovies().head.weightedRating shouldBe 8.0

    val unready = new Projected(rating = Some(8.0))
    unready.repository.upsert("Foo", Some(2024), foo(rating = Some(9.0)).copy(tmdbId = None))
    unready.row.readyToProject shouldBe false
    unready.projector.projection.projectCards(unready.projector.projection.partition(unready.row)) shouldBe 0
    unready.rm.findAllMovies().head.weightedRating shouldBe 8.0
  }

  "a heal that repaired everything" should "remember no phantom venue" in {
    val p = new Projected()
    val id = p.row.id
    p.rm.deleteMovie(p.card)
    p.projector.projection.heal(id, 0, Seq(p.card), Nil) shouldBe HealOutcome.Repaired
    p.projector.memo.healedClean.get(id) shouldBe None
  }

  // A venue whose row unions two slots of the film is rebuilt from the whole film, never from its own slots alone.
  private def venuesOf(row: StoredMovieRecord, titleKey: String): VenueSlots =
    VenueSlots(row.id, row.record.data.toSeq.collect { case (s @ CinemaShowing(cinema, `titleKey`), slot) => cinema -> (s -> slot) }.groupMap(_._1)(_._2))

  "a venue-only change" should "be applied for a venue holding one slot of the film and declined for one holding two" in {
    def projected(slots: (String, String)*): (ReadModelProjector, StoredMovieRecord) = {
      val (projector, repository, _) = fixture()
      repository.upsert("Foo", Some(2024), MovieRecord(tmdbId = Some(TmdbId(1)), data = slots.map { case (key, time) =>
        (CinemaShowing(Multikino, key): Source) -> SourceData(title = Some("Foo"), showtimes = Seq(at(time))) }.toMap))
      projector.onMovieUpsert(repository.findAll().head)
      (projector, repository.findAll().head)
    }
    val (one, oneRow) = projected("a" -> "2026-06-12T20:00")
    val (two, twoRow) = projected("a" -> "2026-06-12T20:00", "b" -> "2026-06-12T22:00")
    one.onVenueSlots(venuesOf(oneRow, "a")) shouldBe VenueVerdict.Applied
    two.onVenueSlots(venuesOf(twoRow, "a")) shouldBe VenueVerdict.Declined(VenueDecline.ProjectorUnionedVenue)
  }

  "the projection memo" should "start unseeded, and learn a row's venues only from rows nothing has projected" in {
    val memo = new ProjectionMemo
    memo.seeded.get() shouldBe false
    val (card, vouched, other) = (CardId("c|2024"), ScreeningId("c|2024|a"), ScreeningId("c|2024|b"))
    memo.lastScreenings.update(card, Map(vouched -> WrittenScreening(5, None), other -> WrittenScreening(6, None)))
    val lesson = Lesson("anchor", Map("g" -> card), Seq(card -> Seq(Lesson.Venue(vouched, output = 5, input = 50), Lesson.Venue(other, output = 99, input = 60))), Set.empty)
    memo.learnFrom(FilmId("row"), lesson)
    memo.lastScreenings.get(card, vouched) shouldBe Some(WrittenScreening(5, Some(50)))     // the row written is the row projected: vouched
    memo.lastScreenings.get(card, other) shouldBe Some(WrittenScreening(6, None))           // drifted content: not vouched
    memo.lastGroups(FilmId("row")) shouldBe RowGroups("anchor", Map("g" -> card), Set.empty)

    val streamed = Lesson("streamed", Map("g" -> card), Seq(card -> Seq(Lesson.Venue(other, output = 6, input = 70))), Set.empty)
    memo.learnFrom(FilmId("row"), streamed)                                                // already learnt: it knows better
    memo.lastScreenings.get(card, other) shouldBe Some(WrittenScreening(6, None))
    memo.lastGroups(FilmId("row")).anchor shouldBe "anchor"
  }
}
