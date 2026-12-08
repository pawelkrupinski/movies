package services.movies

import models.{Multikino, MovieRecord, Showtime, Source, SourceData}
import modules.moviestore.{MongoMovies, MovieStoreSources, MovieStoreTuning}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime
import tools.SpecClock.given

/** The Mongo half of the stranded-row sweep: the `$group` id read, the `_id`-projected
 *  keyset scan (forced onto several pages) and the `$in` delete, against the real
 *  collections. The rule itself is `StrandedSideRowsSpec`'s; this proves the store
 *  answers it — exactly the stranded rows go, a live film keeps every row. */
class StrandedSideRowsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {


  private val tomorrow = Seq(Showtime(LocalDateTime.now.plusDays(1), bookingUrl = None))
  private def slotKey(title: String) = s"multikino␟$title"
  private def film(title: String): MovieRecord = MovieRecord(data = Map[Source, SourceData](
    Multikino -> SourceData(title = Some(title), releaseYear = Some(2026), showtimes = tomorrow)))

  "deleteStrandedSideRows" should "remove exactly the rows whose film has no movies document" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "stranded-side-rows") { db =>
      val screenings = new MongoScreeningsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
      val slots      = new MongoSlotsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
      // One id per page, so the live-id scan has to page (two films ⇒ three fetches).
      val repository = MongoMovies.repository(
        MovieStoreSources(
          Some(db),
          _root_.tools.SpecClock.Pinned,
          normalizer = titleNormalizer,
          screenings = Some(screenings),
          slots = Some(slots),
          stopwatch = _root_.tools.Stopwatch.System),
        tuning = MovieStoreTuning(findAllBatchSize = 1))
      try {
        repository.enabled shouldBe true
        repository.upsert("__stranded-live-a__", Some(2026), film("__stranded-live-a__"))
        repository.upsert("__stranded-live-b__", Some(2026), film("__stranded-live-b__"))
        val liveIds = repository.findAll().map(_.id.value).toSet
        liveIds should have size 2

        // What a delete or merge from before the cascade left behind: rows under ids no
        // document holds — one film in both side collections, one in screenings only.
        screenings.upsertSlot("deadboth|2020", slotKey("deadboth"), ListedShowtimes(tomorrow, None), _root_.tools.SpecClock.PinnedInstant)
        slots.upsertSlot("deadboth|2020", slotKey("deadboth"), SourceData(title = Some("deadboth")), _root_.tools.SpecClock.PinnedInstant)
        screenings.upsertSlot("deadscreeningsonly|1986", slotKey("deadscreeningsonly"), ListedShowtimes(tomorrow, None), _root_.tools.SpecClock.PinnedInstant)
        // A live film's screenings row whose movie_slots twin is gone.
        screenings.upsertSlot(liveIds.head, "kino-x␟twinless", ListedShowtimes(tomorrow, None), _root_.tools.SpecClock.PinnedInstant)

        screenings.filmIdsChecked() shouldBe tools.ReadOutcome.Answered(liveIds + "deadboth|2020" + "deadscreeningsonly|1986")
        slots.filmIdsChecked()      shouldBe tools.ReadOutcome.Answered(liveIds + "deadboth|2020")

        repository.deleteStrandedSideRows() shouldBe StrandedSideRows(screenings = 2, slots = 1, twinless = 1,
          filmIds = Set("deadboth|2020", "deadscreeningsonly|1986"))

        screenings.filmIdsChecked() shouldBe tools.ReadOutcome.Answered(liveIds)
        slots.filmIdsChecked()      shouldBe tools.ReadOutcome.Answered(liveIds)
        liveIds.foreach { id =>
          withClue(s"live film $id\n") {
            screenings.findForFilmChecked(id).required should not be empty
            slots.findForFilmChecked(id).required      should not be empty
          }
        }
        screenings.findForFilmChecked("deadboth|2020")           shouldBe tools.ReadOutcome.Answered(Map.empty)
        slots.findForFilmChecked("deadboth|2020")                shouldBe tools.ReadOutcome.Answered(Map.empty)
        screenings.findForFilmChecked("deadscreeningsonly|1986") shouldBe tools.ReadOutcome.Answered(Map.empty)

        repository.deleteStrandedSideRows() shouldBe StrandedSideRows.none
      } finally repository.close()
    }
}
