package services.readmodel

import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryMovieRepository, VenueSlots, VenueVerdict}
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.SpecClock.given

/** Every screenings write of one projection step reaches the writer as one batch, never a write per row: a single
 *  write is a round trip to Mongo, and a card's rows are written, rebuilt at some venues, trimmed or removed together. */
class ReadModelScreeningBatchesSpec extends AnyFlatSpec with Matchers with ReadModelProjectorFixtures {

  /** The read model, counting the screenings writes it is handed one by one and the batches it is handed. */
  private final class BatchCounting extends InMemoryReadModelRepository {
    val singles = new java.util.concurrent.atomic.AtomicInteger(0)
    val batches = scala.collection.mutable.ListBuffer.empty[(String, Int)]
    override def upsertScreening(s: CityScreening): Unit = { singles.incrementAndGet(); super.upsertScreening(s) }
    override def deleteScreening(id: ScreeningId): Unit = { singles.incrementAndGet(); super.deleteScreening(id) }
    override def upsertScreenings(screenings: Seq[CityScreening]): Unit =
      if screenings.nonEmpty then { batches += "upsert" -> screenings.size; screenings.foreach(super.upsertScreening) }
    override def deleteScreenings(ids: Seq[ScreeningId]): Unit =
      if ids.nonEmpty then { batches += "delete" -> ids.size; ids.foreach(super.deleteScreening) }
    /** Forget what was counted so far: the case's own step is what it asserts. */
    def reset(): Unit = { singles.set(0); batches.clear() }
  }

  private val cinemas = Cinema.all.filter(City.forCinema(_).isDefined).distinct.take(3)

  /** Foo at each of `showing`'s cinemas, with its showtimes there. */
  private def fooAt(showing: Seq[(Cinema, Seq[Showtime])]): StoredMovieRecord =
    StoredMovieRecord.synthesised("Foo", Some(2024), MovieRecord(tmdbId = Some(TmdbId(1)), data =
      (showing.map { case (cinema, times) => (CinemaShowing(cinema, "foo"): Source) -> venueSlot("Foo", times) } :+
        ((Tmdb: Source) -> SourceData(title = Some("Foo")))).toMap), titleNormalizer)

  private val evening = Seq(at("2026-06-12T20:00"))
  private val everywhere = cinemas.map(_ -> evening)

  // A wide US release plays in hundreds of venues: one write per screening document was most of
  // a country's first projection, a round trip each.
  "a card's screenings" should "reach the writer together, as one write" in {
    val repository = new InMemoryMovieRepository(normalizer = titleNormalizer)
    val rm         = new BatchCounting
    val showing    = Seq(at("2026-10-02T18:00"))
    repository.upsert("Foo", Some(2024), MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      Multikino -> slot(showing), Helios -> slot(showing).copy(filmUrl = Some("https://helios/foo")),
      KinoMuza -> slot(showing).copy(filmUrl = Some("https://muza/foo")))))
    sweeperOf(projectorOver(repository, rm)).reconcile()
    rm.findAllScreenings() should have size 3
    rm.singles.get shouldBe 0
    rm.batches.toList shouldBe List("upsert" -> 3)
  }

  "a change at two venues applied from those venues alone" should "write their rows as one write" in {
    val rm        = new BatchCounting
    val projector = projectorOver(new InMemoryMovieRepository(normalizer = titleNormalizer), rm)
    projector.onMovieUpsert(fooAt(everywhere))
    rm.reset()
    val changed = fooAt(cinemas.zipWithIndex.map { (cinema, i) => cinema -> (if i < 2 then evening :+ at("2026-06-13T18:00") else evening) })
    val atTwo   = cinemas.take(2).map(cinema => cinema -> changed.record.data.toSeq.collect {
      case (s @ CinemaShowing(`cinema`, _), slot) => s -> slot }).toMap
    projector.onVenueSlots(VenueSlots(changed.id, atTwo)) shouldBe VenueVerdict.Applied
    rm.singles.get shouldBe 0
    rm.batches.toList shouldBe List("upsert" -> 2)
  }

  "a card that stops showing at two venues" should "delete their rows as one write" in {
    val rm        = new BatchCounting
    val projector = projectorOver(new InMemoryMovieRepository(normalizer = titleNormalizer), rm)
    projector.onMovieUpsert(fooAt(everywhere))
    rm.reset()
    projector.onMovieUpsert(fooAt(everywhere.take(1)))
    rm.findAllScreenings() should have size 1
    rm.singles.get shouldBe 0
    rm.batches.toList shouldBe List("delete" -> 2)
  }

  "a card removed" should "delete its rows as one write" in {
    val rm        = new BatchCounting
    val projector = projectorOver(new InMemoryMovieRepository(normalizer = titleNormalizer), rm)
    val row       = fooAt(everywhere)
    projector.onMovieUpsert(row)
    rm.reset()
    projector.onMovieDelete(row.id)
    rm.findAllScreenings() shouldBe empty
    rm.singles.get shouldBe 0
    rm.batches.toList shouldBe List("delete" -> 3)
  }
}
