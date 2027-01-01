package services.movies

import models.CinemaShowing
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

/** A film's slot rows narrowed to the cinemas asked for, by the cinema their key starts with. */
class SlotKeyedCinemasSpec extends AnyFlatSpec with Matchers {

  private def slotKey(cinema: String, detail: String) = s"$cinema${CinemaShowing.Separator}$detail"

  "A slot key" should "be at a cinema when it starts with that cinema and the separator" in {
    SlotKeyed.isAtCinemas(slotKey("Kino Muza", "main"), Set("Kino Muza", "Helios")) shouldBe true
    SlotKeyed.isAtCinemas(slotKey("Kino Muza", "main"), Set("Helios")) shouldBe false
    SlotKeyed.isAtCinemas("Kino Muza", Set("Kino Muza")) shouldBe false
  }

  "A film's rows" should "keep only the slots at the cinemas, and a failed read stay failed" in {
    val muza    = slotKey("Kino Muza", "main")
    val helios  = slotKey("Helios", "main")
    val narrowed = SlotKeyed.atCinemas(ReadOutcome.Answered(Map(muza -> 1, helios -> 2)), Set("Helios"))
    narrowed shouldBe ReadOutcome.Answered(Map(helios -> 2))

    val failed = ReadOutcome.Failed(tools.ReadFailure.Thrown(new IllegalStateException("down")))
    SlotKeyed.atCinemas(failed, Set("Helios")) shouldBe failed
  }
}
