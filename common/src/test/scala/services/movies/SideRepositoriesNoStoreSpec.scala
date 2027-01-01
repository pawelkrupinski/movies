package services.movies

import models.{FilmId, ListingKey, Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

import java.time.LocalDateTime

/** The side collections with nothing behind them (no MONGODB_URI) decline every write and read back nothing,
 *  and the in-memory twins narrow a film's slots to the cinemas asked for. */
class SideRepositoriesNoStoreSpec extends AnyFlatSpec with Matchers {

  private val at     = _root_.tools.SpecClock.PinnedInstant
  private val film   = FilmId("f|2026")
  private val muza   = s"Kino Muza${models.CinemaShowing.Separator}f"
  private val helios = s"Helios${models.CinemaShowing.Separator}f"
  private val showtime = Showtime(LocalDateTime.of(2026, 6, 8, 18, 0), None)
  private val declined = WriteOutcome.Declined("no-store")

  "A screenings repository with no database" should "decline every write and hold nothing" in {
    val repository = new MongoScreeningsRepository(None, stopwatch = _root_.tools.SpecStopwatch.Frozen)
    repository.replaceFilm(film, Map(muza -> ListedShowtimes(Seq(showtime), None)), at) shouldBe declined
    repository.upsertSlot(film, muza, ListedShowtimes(Seq(showtime), None), at) shouldBe declined
    repository.restampSlot(film, muza, ListingKey.Published("Kino Muza", "f", None, Nil), at) shouldBe declined
    repository.findAll() shouldBe Map.empty
    repository.findAtCinemasChecked(film, Set("Kino Muza")) shouldBe ReadOutcome.Answered(Map.empty)
  }

  "A slots repository with no database" should "decline every write and hold nothing" in {
    val repository = new MongoSlotsRepository(None, stopwatch = _root_.tools.SpecStopwatch.Frozen)
    repository.replaceFilm(film, Map(muza -> SourceData()), at) shouldBe declined
    repository.upsertSlot(film, muza, SourceData(), at) shouldBe declined
    repository.upsertSlots(film, Map(muza -> SourceData()), at) shouldBe declined
    repository.findAllChecked() shouldBe ReadOutcome.Answered(Map.empty)
    repository.findAtCinemasChecked(film, Set("Kino Muza")) shouldBe ReadOutcome.Answered(Map.empty)
  }

  "The in-memory screenings" should "narrow a film's slots to the cinemas asked for" in {
    val repository = new InMemoryScreeningsRepository()
    repository.upsertSlot(film, muza, ListedShowtimes(Seq(showtime), None), at)
    repository.upsertSlot(film, helios, ListedShowtimes(Seq(showtime), None), at)
    repository.findAtCinemasChecked(film, Set("Helios")) shouldBe ReadOutcome.Answered(Map(helios -> Seq(showtime)))
  }

  "The in-memory slots" should "narrow a film's slots to the cinemas asked for" in {
    val repository = new InMemorySlotsRepository()
    repository.upsertSlot(film, muza, SourceData(), at)
    repository.upsertSlot(film, helios, SourceData(), at)
    repository.findAtCinemasChecked(film, Set("Helios")).answered.map(_.keySet) shouldBe Some(Set(helios))
  }
}
