package services.readmodel

import models.{CardId, CityScreening, ScreeningId, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

import java.time.LocalDateTime
import scala.jdk.CollectionConverters.*

/** The read model's reads in a real Mongo: the id and ref projections the reconcile prune uses, one card by its
 *  `_id` range, the server-side counts and the paged screening scans, several pages long. */
class MongoReadModelRepositoryIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "read-model-reads"

  private val dune   = BareResolvedMovie.of("dune", "Dune").copy(shareCard = Some("dune.png"))
  private val arrival = BareResolvedMovie.of("arrival", "Arrival")
  private def row(film: CardId, city: String, venue: String) =
    BareScreening.of(s"${film.value}|$city|$venue", film.value, venue, city)
      .copy(showtimes = Seq(Showtime(LocalDateTime.parse("2031-06-12T18:00"), None)), listingKeys = Seq("listing-key"))

  private val rows = Seq(row(dune._id, "poznan", "Kino Muza"), row(dune._id, "krakow", "Kino Pod Baranami"), row(arrival._id, "poznan", "Kino Muza"))

  private lazy val repository = {
    // Two rows a page: the three screenings take two pages.
    val store = new MongoReadModelRepository(Some(isolated.database), tools.Stopwatch.System, tools.MongoReplies.Paging(batchSize = 2))
    store.upsertMovie(dune)
    store.upsertMovie(arrival)
    store.upsertScreenings(rows)
    store
  }

  "The prune's projections" should "list every card id, every screening's ref and every card's share card" in {
    repository.findAllMovieIdsChecked().answered.map(_.toSet) shouldBe Some(Set(dune._id, arrival._id))
    repository.findAllScreeningRefsChecked().answered.map(_.toSet) shouldBe
      Some(rows.map(r => ScreeningRef(r._id, r.filmId)).toSet)
    repository.findAllShareCardRefsChecked().answered.map(_.toSet) shouldBe
      Some(Set(ShareCardRef(dune._id, Some("dune.png")), ShareCardRef(arrival._id, None)))
  }

  "One card" should "be its movie and exactly its own screenings, or nothing for an unknown card" in {
    val card = repository.findCard(dune._id).answered.get
    card.movie.map(_._id) shouldBe Some(dune._id)
    card.screenings.map(_._id).toSet shouldBe rows.filter(_.filmId == dune._id).map(_._id).toSet

    repository.findCard(CardId("nobody")).answered shouldBe Some(StoredCard(None, Nil))
  }

  "The counts" should "be the documents held, counted server-side" in {
    repository.countMovies() shouldBe ReadOutcome.Answered(2L)
    repository.countScreenings() shouldBe ReadOutcome.Answered(3L)
  }

  "A screening scan" should "hand every row over across pages, and the served scan without the worker-only keys" in {
    val all = Vector.newBuilder[CityScreening]
    repository.foreachScreening(all += _) shouldBe tools.ScanOutcome.Complete
    all.result().map(_._id).toSet shouldBe rows.map(_._id).toSet
    all.result().flatMap(_.listingKeys).toSet shouldBe Set("listing-key")

    val served = Vector.newBuilder[CityScreening]
    repository.foreachServedScreening(served += _) shouldBe tools.ScanOutcome.Complete
    served.result().size shouldBe 3
    served.result().flatMap(_.listingKeys) shouldBe Nil
  }

  "A read model with no database" should "hold nothing and fail the reads that need one" in {
    val absent = new MongoReadModelRepository(None, tools.Stopwatch.System)
    absent.enabled shouldBe false
    absent.findAllMovieIdsChecked() shouldBe ReadOutcome.Answered(Nil)
    absent.findCard(dune._id) shouldBe a[ReadOutcome.Failed]
    absent.countMovies() shouldBe a[ReadOutcome.Failed]
    absent.countScreenings() shouldBe a[ReadOutcome.Failed]
    absent.foreachScreening(_ => ()) shouldBe tools.ScanOutcome.Complete
  }

  "The change streams" should "deliver an upsert and a delete of a card, and of a screening, as they happen" in {
    val store = new MongoReadModelRepository(Some(isolated.database), tools.Stopwatch.System)
    val checkpoint = store.streamCheckpoint().answered
    checkpoint shouldBe defined

    val upserted = new java.util.concurrent.ConcurrentLinkedQueue[CardId]()
    val deleted  = new java.util.concurrent.ConcurrentLinkedQueue[CardId]()
    val rowsSeen = new java.util.concurrent.ConcurrentLinkedQueue[ScreeningId]()
    val rowsGone = new java.util.concurrent.ConcurrentLinkedQueue[ScreeningId]()
    val movieWatch = store.watchMovies(m => { upserted.add(m._id); () }, id => { deleted.add(id); () }, checkpoint).get
    val rowWatch   = store.watchScreenings(r => { rowsSeen.add(r._id); () }, id => { rowsGone.add(id); () }, checkpoint).get
    tools.SpecCleanup.afterwards { movieWatch.close(); rowWatch.close() } {
      val film = BareResolvedMovie.of("streamed", "Streamed")
      val screening = row(film._id, "poznan", "Kino Muza")
      store.upsertMovie(film)
      store.upsertScreening(screening)
      tools.Eventually.eventually({
        upserted.asScala.toSeq should contain(film._id)
        rowsSeen.asScala.toSeq should contain(screening._id)
      })
      movieWatch.live shouldBe true

      store.deleteMovie(film._id)
      store.deleteScreening(screening._id)
      tools.Eventually.eventually({
        deleted.asScala.toSeq should contain(film._id)
        rowsGone.asScala.toSeq should contain(screening._id)
      })
    }
  }
}
