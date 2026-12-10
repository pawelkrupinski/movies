package services.movies

import models.FilmId

import java.time.Instant

import models.{Cinema, CinemaShowing}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ChangeStreamLiveness

/** The pure decisions split out of the repository's effectful methods: what a side-collection change names, which
 *  upsert branch a gate or landing takes, what a slot update becomes, and how a screenings patch orders its writes. */
class MixedSplitDecisionsSpec extends AnyFlatSpec with Matchers {

  private val venue: Cinema = Cinema.byDisplayName.values.head
  private val slot          = s"${venue.displayName}${CinemaShowing.Separator}title-key"

  "SideChangeCursor.venueOf" should "name the cinema of a screenings row at a known venue's slot" in {
    SideChangeCursor.venueOf(ChangeStreamLiveness.Screenings, SlotKeyed.idOf(FilmId("film"), slot), FilmId("film")) shouldBe Some(venue)
  }

  it should "name none for a film-level row, another collection or an unknown slot" in {
    SideChangeCursor.venueOf(ChangeStreamLiveness.Screenings, SideRowId("film"), FilmId("film")) shouldBe None
    SideChangeCursor.venueOf(ChangeStreamLiveness.Slots, SlotKeyed.idOf(FilmId("film"), slot), FilmId("film")) shouldBe None
    SideChangeCursor.venueOf(ChangeStreamLiveness.Screenings, SlotKeyed.idOf(FilmId("film"), "nowhere"), FilmId("film")) shouldBe None
  }

  "UpsertGate.isClear" should "let only a clear gate write" in {
    UpsertGate.Clear.isClear shouldBe true
    UpsertGate.Held.isClear shouldBe false
    UpsertGate.Unknown(new RuntimeException("unreadable")).isClear shouldBe false
  }

  "UpsertLanding.fold" should "hand a refusal its detail and run the landing otherwise" in {
    UpsertLanding.Held("dup").fold(d => s"held $d", "landed") shouldBe "held dup"
    UpsertLanding.Landed.fold(d => s"held $d", "landed") shouldBe "landed"
  }

  private val at = Instant.parse("2026-12-03T10:00:00Z")
  private val film = InMemorySlotRows.FilmRows[Int](Map("a" -> 1), Map("a" -> Instant.EPOCH))

  "FilmRows.replacedIfPresent" should "replace and stamp a present row the change alters" in {
    InMemorySlotRows.FilmRows.replacedIfPresent(Some(film), "a", _ + 1, at) shouldBe
      Some(InMemorySlotRows.FilmRows[Int](Map("a" -> 2), Map("a" -> at)))
  }

  it should "leave an identical row, an absent row and an absent film as they were" in {
    InMemorySlotRows.FilmRows.replacedIfPresent(Some(film), "a", identity, at) shouldBe Some(film)
    InMemorySlotRows.FilmRows.replacedIfPresent(Some(film), "b", _ + 1, at) shouldBe Some(film)
    InMemorySlotRows.FilmRows.replacedIfPresent[Int](None, "a", _ + 1, at) shouldBe None
  }

  "ScreeningsWrites" should "split its rows into upserts and deletions, restamps apart" in {
    val row    = ListedShowtimes(Seq.empty, None)
    val writes = ScreeningsWrites(Map("up" -> Some(row), "gone" -> None), Map.empty)
    writes.upserts shouldBe Seq("up" -> row)
    writes.deletions shouldBe Seq("gone")
    ScreeningsWrites.none.upserts shouldBe empty
    ScreeningsWrites.none.deletions shouldBe empty
  }
}
