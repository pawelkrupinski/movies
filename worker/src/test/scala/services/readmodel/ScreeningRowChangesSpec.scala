package services.readmodel

import models.CityScreening
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a card's diff writes, decided from the remembered rows and the plan alone. */
class ScreeningRowChangesSpec extends AnyFlatSpec with Matchers {
  private def row(venue: String, url: Option[String] = None) = CityScreening(s"f|c|$venue", "f", "c", venue, url, Nil)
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
}
