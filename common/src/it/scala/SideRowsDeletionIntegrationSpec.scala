package services.movies

import _root_.integration.MongoMovieStores
import models.{FilmId, Showtime, SourceData}
import org.mongodb.scala.MongoDatabase
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}

/** The side collections' keyed rows in a real Mongo: which films and row ids they hold, when each row was written,
 *  and the four ways rows leave (a slot, a film, a set of films, a set of row ids). One contract, both collections. */
class SideRowsDeletionIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val written = Instant.parse("2026-10-01T10:00:00Z")
  private val dune    = FilmId("dune|2021")
  private val anora   = FilmId("anora|2024")
  private val arrival = FilmId("arrival|2016")
  private val showtime = Showtime(LocalDateTime.parse("2031-06-12T18:00"), None)

  private def behaves(name: String, open: MongoDatabase => (SlotKeyedRows, (FilmId, String) => Unit)): Unit =
    name should "list its films and row ids, and age each row by the write that made it" in tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "side-rows-listing") { db =>
      val (rows, put) = open(db)
      put(dune, "Kino Muza␟dune"); put(dune, "Helios␟dune"); put(anora, "Kino Muza␟anora")

      rows.filmIdsChecked().answered shouldBe Some(Set(dune, anora))
      val ids = rows.rowIdsChecked().answered.get
      ids.size shouldBe 3
      rows.rowWrittenAtChecked().answered.map(_.keySet) shouldBe Some(ids)
      rows.rowWrittenAtChecked().answered.get.values.toSet shouldBe Set(written)
    }

    it should "drop one slot, one film, a set of films and a set of row ids" in tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "side-rows-deleting") { db =>
      val (rows, put) = open(db)
      put(dune, "Kino Muza␟dune"); put(dune, "Helios␟dune"); put(anora, "Kino Muza␟anora"); put(arrival, "Kino Muza␟arrival")

      rows.deleteSlot(dune, "Helios␟dune") shouldBe WriteOutcome.Written
      rows.rowIdsChecked().answered.get.size shouldBe 3
      rows.deleteFilm(dune) shouldBe WriteOutcome.Written
      rows.filmIdsChecked().answered shouldBe Some(Set(anora, arrival))
      rows.deleteFilms(Set(anora)) shouldBe 1L
      rows.deleteRows(rows.rowIdsChecked().answered.get) shouldBe 1L
      rows.filmIdsChecked().answered shouldBe Some(Set.empty[FilmId])
    }

  behaves("The screenings collection", db => {
    val repository = MongoMovieStores.screenings(db)
    (repository, (film, slot) => { repository.upsertSlot(film, slot, ListedShowtimes(Seq(showtime), None), written); () })
  })
  behaves("The slots collection", db => {
    val repository = MongoMovieStores.slots(db)
    (repository, (film, slot) => { repository.upsertSlot(film, slot, SourceData(), written); () })
  })
}
