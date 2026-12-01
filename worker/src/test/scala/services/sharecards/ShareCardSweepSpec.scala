package services.sharecards

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ShareCardBackfill.{Disk, Tracked}

/** What a backfill sweep tracks and leaves to ask for, decided from the read model's films and what the disk holds. */
class ShareCardSweepSpec extends AnyFlatSpec with Matchers {
  private val t0 = Instant.parse("2026-12-01T10:00:00Z")
  private def inputs(id: String, posters: Seq[String] = Seq("p")) =
    ShareCardInputs(id, "pl", id, None, Nil, posters, None, None, None, None, None, None, "h")

  "The films tracked after a sweep" should "be those on screen, stamped with the sweep's time" in {
    val kept = ShareCardBackfill.retained(Seq("a" -> inputs("a"), "b" -> inputs("b")), Map.empty, Map.empty, t0)
    kept shouldBe Map("a" -> Tracked(inputs("a"), t0), "b" -> Tracked(inputs("b"), t0))
  }

  it should "leave out a film that left after the read began, and keep one the projection tracked after it" in {
    val newer = Tracked(inputs("c"), t0.plusSeconds(5))
    val older = Tracked(inputs("d"), t0.minusSeconds(5))
    val kept  = ShareCardBackfill.retained(Seq("a" -> inputs("a"), "b" -> inputs("b")), Map("c" -> newer, "d" -> older),
      Map("a" -> t0.plusSeconds(1), "b" -> t0.minusSeconds(1)), t0)
    kept.keySet shouldBe Set("b", "c")
    kept("c") shouldBe newer
  }

  "A sweep" should "leave uncovered the films with no card, pending in screen order, and list the posterless ones" in {
    val kept = Map("a" -> Tracked(inputs("a"), t0), "b" -> Tracked(inputs("b"), t0), "c" -> Tracked(inputs("c"), t0))
    val disk = Map("a" -> Disk(covered = false, posterless = false), "b" -> Disk(covered = true, posterless = true), "c" -> Disk(covered = false, posterless = false))
    val plan = ShareCardBackfill.sweepOf(Seq("c", "a", "b"), kept, disk)
    plan.uncovered shouldBe Set("a", "c")
    plan.pending shouldBe Vector("c", "a")
    plan.posterless shouldBe List(inputs("b"))
  }

  "A card on disk" should "be covered, and posterless when the version drew no poster though the inputs have one" in {
    val in = inputs("a")
    Disk.of(in, None) shouldBe Disk(covered = false, posterless = false)
    Disk.of(in, Some("some-version")) shouldBe Disk(covered = true, posterless = false)
    Disk.of(in, Some(in.version(None))) shouldBe Disk(covered = true, posterless = true)
  }
}
