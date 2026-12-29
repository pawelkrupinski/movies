package services.readmodel

import models.{CardId, CitySlug, ScreeningId}

import java.time.LocalDateTime

import models.{CityScreening, Showtime, SourceData, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What a card's diff writes, decided from the remembered rows and the plan alone. */
class ScreeningRowChangesSpec extends AnyFlatSpec with Matchers {
  private def row(venue: String, url: Option[String] = None) = CityScreening(ScreeningId(s"f|c|$venue"), CardId("f"), CitySlug("c"), venue, url, Nil)
  private def planned(r: CityScreening, input: Int) = PlannedScreening(r._id, input, Some(r))

  "A card's changes" should "upsert a row whose hash moved and leave an unmoved one" in {
    val same  = row("A")
    val moved = row("B", Some("u"))
    val previous = Map(same._id -> WrittenScreening(same.##, Some(1)), moved._id -> WrittenScreening(0, Some(2)))
    val changes  = ScreeningRowWrites.changesOf(previous, Seq(planned(same, 1), planned(moved, 2)))
    changes.upserts shouldBe Seq(moved)
    changes.deletes shouldBe Nil
    changes.memory shouldBe Map(same._id -> WrittenScreening(same.##, Some(1)), moved._id -> WrittenScreening(moved.##, Some(2)))
  }

  it should "carry a row not rebuilt and delete a venue no longer planned" in {
    val kept = row("A")
    val gone = row("B")
    val previous = Map(kept._id -> WrittenScreening(7, Some(1)), gone._id -> WrittenScreening(8, Some(2)))
    val changes  = ScreeningRowWrites.changesOf(previous, Seq(PlannedScreening(kept._id, 1, None)))
    changes.upserts shouldBe Nil
    changes.deletes shouldBe Seq(gone._id)
    changes.memory shouldBe Map(kept._id -> WrittenScreening(7, Some(1)))
  }

  it should "upsert every row of a card written for the first time" in {
    val a = row("A")
    ScreeningRowWrites.changesOf(Map.empty, Seq(planned(a, 1))).upserts shouldBe Seq(a)
  }

  private def venue(url: String, day: Int): ReadModelProjection.VenueScreening =
    ReadModelProjection.venueOf(UkRoster("PrinceCharlesLondon"),
      SourceData(title = Some("Troy"), showtimes = Seq(Showtime(LocalDateTime.of(2026, 11, day, 11, 45), bookingUrl = Some(url)))), CardId("troy|2004")).get

  "A venue-only apply" should "keep a venue whose input is the remembered one and write nothing" in {
    val v     = venue("https://a", 14)
    val known = WrittenScreening(1, Some(v.inputHash))
    val applied = ScreeningRowWrites.venuesApplied(_ => Some(known), Seq(v))
    applied.updated shouldBe Seq(v._id -> known)
    applied.upserts shouldBe Nil
  }

  it should "rebuild a venue whose input moved, writing it only when its output differs" in {
    val v       = venue("https://a", 14)
    val written = ScreeningRowWrites.venuesApplied(_ => Some(WrittenScreening(1, Some(0))), Seq(v))
    written.upserts shouldBe Seq(v.screening)
    written.updated shouldBe Seq(v._id -> WrittenScreening(v.screening.##, Some(v.inputHash)))

    val unchanged = ScreeningRowWrites.venuesApplied(_ => Some(WrittenScreening(v.screening.##, Some(0))), Seq(v))
    unchanged.upserts shouldBe Nil
    unchanged.updated shouldBe Seq(v._id -> WrittenScreening(v.screening.##, Some(v.inputHash)))
  }

  it should "write a venue the memo holds no row for" in {
    val v = venue("https://a", 14)
    val applied = ScreeningRowWrites.venuesApplied(_ => None, Seq(v))
    applied.upserts shouldBe Seq(v.screening)
    applied.updated shouldBe Seq(v._id -> WrittenScreening(v.screening.##, Some(v.inputHash)))
  }

  /** The row writes over an in-memory read model, with the metrics they send. */
  private final class Writes {
    val readModel = new InMemoryReadModelRepository()
    val metrics   = new RecordingReadModelProjectionMetrics()
    val memo      = new ScreeningMemo
    val rows      = new ScreeningRowWrites(readModel, metrics, memo)
    def written: Map[(String, String), Int] = metrics.writes.toMap
  }
  private val Upsert = ReadModelProjectionMetrics.Op.Upsert
  private val Delete = ReadModelProjectionMetrics.Op.Delete
  private val Screening = ReadModelProjectionMetrics.Target.Screening

  "A card's diff" should "meter the rows it upserts and the rows it deletes, each only when there are any" in {
    val w = new Writes
    val (a, b) = (row("A"), row("B"))
    w.rows.diff(CardId("f"), Seq(planned(a, 1), planned(b, 2)))
    w.written shouldBe Map((Screening, Upsert) -> 2)

    w.rows.diff(CardId("f"), Seq(planned(a, 1), planned(b, 2)))                 // nothing moved: nothing written, nothing metered
    w.written shouldBe Map((Screening, Upsert) -> 2)

    w.rows.diff(CardId("f"), Seq(PlannedScreening(a._id, 1, None)))             // B gone: a delete, no upsert
    thePoint {
      w.written shouldBe Map((Screening, Upsert) -> 2, (Screening, Delete) -> 1)
      w.memo.of(CardId("f")).keySet shouldBe Set(a._id)
    }
  }

  it should "meter nothing for the rows it upserts when it only deletes" in {
    val w = new Writes
    w.memo.update(CardId("f"), Map(row("A")._id -> WrittenScreening(1, Some(1))))
    w.rows.diff(CardId("f"), Nil)
    w.written shouldBe Map((Screening, Delete) -> 1)
  }

  "A venue-only apply" should "meter the rows it upserts, and none when no row moved" in {
    val w = new Writes
    val v = venue("https://a", 14)
    w.memo.update(CardId("troy|2004"), Map(v._id -> WrittenScreening(v.screening.##, Some(v.inputHash))))
    w.rows.applyVenues(CardId("troy|2004"), Seq(v))
    w.written shouldBe Map.empty

    val moved = venue("https://b", 14)
    w.memo.update(CardId("troy|2004"), Map(moved._id -> WrittenScreening(1, Some(0))))
    w.rows.applyVenues(CardId("troy|2004"), Seq(moved))
    thePoint {
      w.written shouldBe Map((Screening, Upsert) -> 1)
      w.readModel.findAllScreenings() shouldBe Seq(moved.screening)
    }
  }
}
