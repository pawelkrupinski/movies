package services.movies

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import models.{FilmId, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A decorator over a side store forwards the WHOLE repository contract, defaults included:
 * a member it leaves to the trait's default swaps the real store's read or write shape for the
 * fallback (the per-slot loop for the batched `upsertSlots`, film ids for row ids on the change
 * cursor, a whole-film read for a venue read), so the spec in front of a Mongo store would run a
 * different repository from production's. The stores below record which members they were reached by.
 */
class SideRepositoryDecoratorsSpec extends AnyFlatSpec with Matchers {
  private val film = FilmId("film|2026")
  private val at   = tools.SpecClock.PinnedInstant
  private val ignoreRow: (SideRowId, () => Unit) => Unit = (_, _) => ()

  private final class Reached {
    private val names = new ConcurrentLinkedQueue[String]()
    def note(name: String): Unit = { names.add(name); () }
    def all: Set[String] = names.asScala.toSet
  }

  /** A store that notes its row-level watch being reached. */
  private trait RecordsWatch extends SlotKeyedRows {
    def reached: Reached
    override def watchRowsApplied(onChange: (SideRowId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] = {
      reached.note("watchRowsApplied")
      super.watchRowsApplied(onChange, demand)
    }
  }

  private def recordingSlots(noted: Reached): InMemorySlotsRepository = new InMemorySlotsRepository() with RecordsWatch {
    val reached = noted
    override def upsertSlots(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant) = { reached.note("upsertSlots"); super.upsertSlots(filmId, slots, at) }
    override def findAtCinemasChecked(filmId: FilmId, cinemas: Set[String]) = { reached.note("findAtCinemasChecked"); super.findAtCinemasChecked(filmId, cinemas) }
  }

  private def recordingScreenings(noted: Reached): InMemoryScreeningsRepository = new InMemoryScreeningsRepository() with RecordsWatch {
    val reached = noted
    override def findAtCinemasChecked(filmId: FilmId, cinemas: Set[String]) = { reached.note("findAtCinemasChecked"); super.findAtCinemasChecked(filmId, cinemas) }
  }

  "CountingSlotsRepository" should "reach the store's own batched write, venue read and row-level watch" in {
    val reached = new Reached
    val counting = new CountingSlotsRepository(recordingSlots(reached))

    counting.upsertSlots(film, Map("Kino␟film" -> SourceData(title = Some("Wonka"))), at)
    counting.findAtCinemasChecked(film, Set("Kino")) shouldBe a[tools.ReadOutcome.Answered[?]]
    counting.watchRowsApplied(ignoreRow, ChangeStreamDemand.unbounded)

    reached.all shouldBe Set("upsertSlots", "findAtCinemasChecked", "watchRowsApplied")
    counting.writes.get shouldBe 1       // the batched write is ONE write, as the store pays it
    counting.filmReadCalls.get shouldBe 0 // a venue read is no whole-film read
  }

  it should "count an empty batch as no write, as the store answers it without a write" in {
    val counting = new CountingSlotsRepository(new InMemorySlotsRepository())
    counting.upsertSlots(film, Map.empty, at) shouldBe WriteOutcome.Written
    counting.writes.get shouldBe 0
  }

  "CountingScreeningsRepository" should "reach the store's own venue read and row-level watch" in {
    val reached = new Reached
    val counting = new CountingScreeningsRepository(recordingScreenings(reached))

    counting.findAtCinemasChecked(film, Set("Kino")) shouldBe a[tools.ReadOutcome.Answered[?]]
    counting.watchRowsApplied(ignoreRow, ChangeStreamDemand.unbounded)

    reached.all shouldBe Set("findAtCinemasChecked", "watchRowsApplied")
    counting.filmReadCalls.get shouldBe 0
  }

  "UnreadableScreeningsRepository" should "reach the store's own row-level watch, and fail every read" in {
    val reached = new Reached
    val unreadable = new UnreadableScreeningsRepository(recordingScreenings(reached))

    unreadable.watchRowsApplied(ignoreRow, ChangeStreamDemand.unbounded)
    reached.all shouldBe Set("watchRowsApplied")

    List(unreadable.findAtCinemasChecked(film, Set("Kino")), unreadable.findForFilmChecked(film),
      unreadable.findForFilmsChecked(Set(film)), unreadable.filmIdsChecked(), unreadable.rowIdsChecked(),
      unreadable.rowWrittenAtChecked()).foreach(_ shouldBe a[tools.ReadOutcome.Failed])
    reached.all shouldBe Set("watchRowsApplied") // a failing read never reaches the store
  }
}
