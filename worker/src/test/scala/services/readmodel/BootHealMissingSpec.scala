package services.readmodel

import models.{CardId, ScreeningId}

import models.FilmId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the boot check finds a row short of, from what the read model serves alone. */
class BootHealMissingSpec extends AnyFlatSpec with Matchers {
  private val id = FilmId("f1")

  "A row" should "have no gap when its card and venues are served" in {
    val served = ReadModelBootHeal.Served(Set(CardId("f1")), Some(Set(ScreeningId("f1|poznan|Muza"))), Set.empty)
    ReadModelBootHeal.missingOf(served, id, Seq(CardId("f1")), Seq(ScreeningId("f1|poznan|Muza")), 7) shouldBe None
  }

  it should "report the cards and venues it lacks" in {
    val served = ReadModelBootHeal.Served(Set.empty, Some(Set.empty), Set.empty)
    ReadModelBootHeal.missingOf(served, id, Seq(CardId("f1")), Seq(ScreeningId("f1|poznan|Muza")), 7) shouldBe
      Some(MissingAtBoot(id, 7, Seq(CardId("f1")), Seq(ScreeningId("f1|poznan|Muza")), refile = false))
  }

  it should "call a missing venue a re-file when its card and venue are served under another city" in {
    val served = ReadModelBootHeal.Served(Set(CardId("f1")), Some(Set(ScreeningId("f1|krakow|Muza"))), Set(("f1", "Muza")))
    ReadModelBootHeal.missingOf(served, id, Seq(CardId("f1")), Seq(ScreeningId("f1|poznan|Muza")), 7) shouldBe
      Some(MissingAtBoot(id, 7, Nil, Seq(ScreeningId("f1|poznan|Muza")), refile = true))
  }

  it should "not look for venues the read model could not list" in {
    val served = ReadModelBootHeal.Served(Set(CardId("f1")), None, Set.empty)
    ReadModelBootHeal.missingOf(served, id, Seq(CardId("f1")), Seq(ScreeningId("f1|poznan|Muza")), 7) shouldBe None
  }

  "A boot heal's written rows" should "split into those lost and those refiled, dropping rows not written" in {
    ReadModelBootHeal.lostAndRefiled(Seq(("a", HealOutcome.Repaired, false), ("b", HealOutcome.Repaired, true), ("c", HealOutcome.Unrepaired, true), ("d", HealOutcome.Unrepaired, false), ("e", HealOutcome.NotProjected, false))) shouldBe
      ((Seq("a"), Seq("b")))
  }
}
