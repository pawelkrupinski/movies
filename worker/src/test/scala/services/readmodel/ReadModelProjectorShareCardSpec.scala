package services.readmodel

import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.InMemoryMovieRepository
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.{Instant, LocalDateTime}
import scala.concurrent.duration.*
import tools.SpecClock.given
import tools.ThePoint.thePoint

/** The projection's share-card seam: `shareCard` on `web_movies`, and the first-publish gate. */
class ReadModelProjectorShareCardSpec extends AnyFlatSpec with Matchers {

  private val T0 = Instant.parse("2026-06-01T10:00:00Z")

  /** The ledger as the projection sees it: which cards exist is set by the spec. */
  private final class ScriptedLedger extends ShareCardLedger {
    var cards     = Map.empty[CardId, String]
    val requested = scala.collection.mutable.Buffer.empty[(CardId, Instant)]
    val projected = scala.collection.mutable.Buffer.empty[CardId]
    val landed    = scala.collection.mutable.Buffer.empty[CardId]
    def current(movie: ResolvedMovie): Option[String]      = cards.get(movie._id)
    def readyToPublish(movie: ResolvedMovie): Boolean      = cards.contains(movie._id)
    def requestFirstCard(movie: ResolvedMovie, until: Instant): Unit = requested += (movie._id -> until)
    def onPendingCardLanded(filmId: CardId): Unit          = landed += filmId
    def onProjected(movie: ResolvedMovie): Unit = projected += movie._id
    def onUnscreened(movie: ResolvedMovie): Unit = projected += movie._id
    val retired = scala.collection.mutable.Buffer.empty[CardId]
    def onRetired(filmId: CardId): Unit                    = retired += filmId
  }

  private def slot(screened: Boolean) = SourceData(title = Some("Foo"), releaseYear = Some(2024), filmUrl = Some("https://mk/foo"),
    showtimes = if (screened) Seq(Showtime(LocalDateTime.parse("2026-06-02T18:00"), None)) else Nil)
  private def record(rating: Double, screened: Boolean = true) =
    MovieRecord(imdbRating = Some(rating), tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](Multikino -> slot(screened)))

  private class Setup(val repository: InMemoryMovieRepository = new InMemoryMovieRepository(normalizer = titleNormalizer)) {
    val clock      = new tools.MutableClock(T0)
    val ledger     = new ScriptedLedger
    val readModel  = new InMemoryReadModelRepository()
    val projector  = ReadModelProjector(repository, readModel, readModel, shareCardGate = new ShareCardGate(ledger, settings.ShareCardFirstHold(2.minutes)), stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = clock, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    def upsert(rating: Double, screened: Boolean = true): CardId = {
      repository.upsert("Foo", Some(2024), record(rating, screened))
      val row = repository.findAll().head
      projector.onMovieUpsert(row)
      ReadModelProjection.filmId(row)
    }
    def published(id: CardId): Option[ResolvedMovie] = readModel.findAllMovies().find(_._id == id)
  }

  "A new film" should "not be published before its share card exists" in new Setup {
    val id = upsert(7.5)
    published(id) shouldBe None
    readModel.findAllScreenings() shouldBe empty
    ledger.requested.toSeq shouldBe Seq(id -> T0.plusSeconds(120))

    ledger.cards = Map(id -> "card-a.jpg")       // the render task finished
    projector.refreshShareCard(id)
    published(id).map(_.shareCard) shouldBe Some(Some("card-a.jpg"))
    published(id).map(_.shareCardPending) shouldBe Some(false)
    readModel.findAllScreenings() should not be empty
  }

  it should "be published anyway, with the fallback and marked pending, once its hold runs out" in new Setup {
    val id = upsert(7.5)
    clock.setTo(T0.plusSeconds(119))
    projector.releaseExpiredHolds()
    published(id) shouldBe None

    clock.setTo(T0.plusSeconds(120))
    projector.releaseExpiredHolds()
    published(id).map(m => (m.shareCard, m.shareCardPending)) shouldBe Some((None, true))
  }

  it should "keep its hold, not drop it, when its row cannot be read as the hold runs out" in {
    val unreadable = new services.movies.UnreadableByIdMovieRepository(titleNormalizer = titleNormalizer)
    unreadable.failing.set(false)
    new Setup(unreadable) {
      val id = upsert(7.5)
      clock.setTo(T0.plusSeconds(120))
      unreadable.failing.set(true)
      // Unread is not gone: the task must fail (and retry), not forget the card.
      an[IllegalStateException] should be thrownBy projector.releaseExpiredHolds()
      published(id) shouldBe None

      unreadable.failing.set(false)
      projector.releaseExpiredHolds()
      thePoint {
        published(id).map(_.shareCardPending) shouldBe Some(true)
      }
    }
  }

  it should "lose its hold when its row stops being ready, instead of re-projecting that row on every change event" in new Setup {
    val id = upsert(7.5)
    projector.heldCards shouldBe Set(id)
    // Its TMDB resolve is re-opened: the row no longer projects, so nothing would ever release the hold.
    repository.upsert("Foo", Some(2024), record(7.5).copy(tmdbId = None))
    projector.onMovieUpsert(repository.findAll().head)
    projector.heldCards shouldBe empty
  }

  it should "lose its pending mark, and have the scrapers told, when its card finally lands" in new Setup {
    val id = upsert(7.5)
    clock.setTo(T0.plusSeconds(121))
    projector.releaseExpiredHolds()
    upsert(7.6)                                              // still no card: stays pending
    published(id).map(_.shareCardPending) shouldBe Some(true)
    ledger.landed shouldBe empty

    ledger.cards = Map(id -> "card-b.jpg")
    projector.refreshShareCard(id)
    published(id).map(m => (m.shareCard, m.shareCardPending)) shouldBe Some((Some("card-b.jpg"), false))
    ledger.landed.toSeq shouldBe Seq(id)
  }

  "A published film whose card inputs change" should "not be gated: it keeps its current card and is written at once" in new Setup {
    val id = upsert(7.5)
    ledger.cards = Map(id -> "card-old.jpg")
    projector.refreshShareCard(id)
    published(id).map(_.shareCard) shouldBe Some(Some("card-old.jpg"))
    ledger.projected.clear()
    ledger.requested.clear()

    // A rating moves; the ledger has no card for the new inputs yet, so it answers the old one.
    upsert(8.2)
    published(id).map(m => (m.ratings.imdb, m.shareCard)) shouldBe Some((Some(8.2), Some("card-old.jpg")))
    ledger.projected.toSeq shouldBe Seq(id)
    ledger.requested shouldBe empty
    projector.heldCards shouldBe empty
  }

  "A film whose document exists but that is on no screen" should "be held like a new film when it comes back on screen" in new Setup {
    // Published once, then off the screens: the daily prune has retired its card since.
    val id = upsert(7.5)
    ledger.cards = Map(id -> "card.jpg?v=0")
    projector.refreshShareCard(id)
    upsert(7.5, screened = false)
    readModel.findAllScreenings() shouldBe empty
    ledger.cards = Map.empty
    ledger.requested.clear()
    ledger.projected.clear()

    // Back on screen with an unchanged document: nothing may serve it before its card exists.
    upsert(7.5)
    readModel.findAllScreenings() shouldBe empty
    ledger.requested.map(_._1).toSeq shouldBe Seq(id)
    ledger.retired shouldBe empty
    published(id) should not be empty                 // the unserved document is left alone

    ledger.cards = Map(id -> "card.jpg?v=1")
    projector.refreshShareCard(id)
    published(id).map(_.shareCard) shouldBe Some(Some("card.jpg?v=1"))
    readModel.findAllScreenings() should not be empty
  }

  "A film first published with no screenings" should "be held when its first screenings arrive" in new Setup {
    val id = upsert(7.5, screened = false)
    published(id) should not be empty
    ledger.requested shouldBe empty

    upsert(7.5)
    readModel.findAllScreenings() shouldBe empty
    ledger.requested.map(_._1).toSeq shouldBe Seq(id)
  }

  "A film dropped from the read model" should "have its share-card files retired at once" in new Setup {
    val id = upsert(7.5)
    ledger.cards = Map(id -> "card.jpg?v=0")
    projector.refreshShareCard(id)
    projector.onMovieDelete(repository.findAll().head.id)
    published(id) shouldBe None
    ledger.retired.toSeq shouldBe Seq(id)
  }

  it should "have its share-card files retired even when one of its screenings deletes throws" in {
    val failing = new InMemoryReadModelRepository() {
      override def deleteScreening(id: ScreeningId): Unit = throw new RuntimeException("simulated screenings delete failure")
    }
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val ledger     = new ScriptedLedger
    val projector  = ReadModelProjector(repository, failing, failing, shareCardGate = new ShareCardGate(ledger, settings.ShareCardFirstHold(ShareCardGate.DefaultFirstCardHold)), stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    repository.upsert("Foo", Some(2024), record(7.5))
    val row = repository.findAll().head
    val id  = ReadModelProjection.filmId(row)
    ledger.cards = Map(id -> "card.jpg?v=0")
    projector.onMovieUpsert(row)
    failing.findAllScreenings() should not be empty
    // The card document is gone once the delete throws, so nothing will ever retire it again.
    a[RuntimeException] should be thrownBy projector.onMovieDelete(row.id)
    failing.findAllMovies() shouldBe empty
    ledger.retired.toSeq shouldBe Seq(id)
  }

  "With no share cards at all" should "publish at once, carrying no card" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val readModel  = new InMemoryReadModelRepository()
    val projector  = ReadModelProjector(repository, readModel, readModel, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned, cpuClock = _root_.tools.ThreadCpuClock.threadMxBean)
    repository.upsert("Foo", Some(2024), record(7.5))
    projector.onMovieUpsert(repository.findAll().head)
    readModel.findAllMovies().map(_.shareCard) shouldBe Seq(None)
  }
}
