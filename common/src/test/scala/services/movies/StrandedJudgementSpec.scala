package services.movies

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import StrandedJudgement.{Scan, Verdict}

/** The pure decisions of [[StrandedSideRows.sweep]]: no store, no scan. */
class StrandedJudgementSpec extends AnyFlatSpec with Matchers {

  "the scan decision" should "refuse when neither side read, skip when both are empty, and scan otherwise" in {
    StrandedJudgement.scan(SideFilms(None, None)) shouldBe Scan.Unreadable
    StrandedJudgement.scan(SideFilms(Some(Set.empty), Some(Set.empty))) shouldBe Scan.NoSideRows
    StrandedJudgement.scan(SideFilms(None, Some(Set("a")))) shouldBe Scan.Needed
  }

  "the verdict" should "refuse an incomplete or empty corpus, and convict only the films it does not hold" in {
    StrandedJudgement.judge(Set("a"), None) shouldBe Verdict.Incomplete
    StrandedJudgement.judge(Set("a"), Some(Set.empty)) shouldBe Verdict.Empty
    StrandedJudgement.judge(Set("a"), Some(Set("a", "b"))) shouldBe Verdict.AllLive
    StrandedJudgement.judge(Set("a", "c"), Some(Set("a", "b"))) shouldBe Verdict.Stranded(Set("c"))
  }

  "the side films" should "pool both stores' ids as candidates, an unreadable one adding none" in {
    SideFilms(Some(Set("a")), None).candidates shouldBe Set("a")
    SideFilms(Some(Set("a")), Some(Set("b"))).candidates shouldBe Set("a", "b")
  }

  "the twin judgement" should "convict screenings rows without a slots twin, and nothing when either read failed" in {
    StrandedJudgement.twinless(Some(Set("a", "b")), Some(Set("a"))) shouldBe StrandedJudgement.Twins.Gone(Set("b"))
    StrandedJudgement.twinless(Some(Set("a")), Some(Set("a", "z"))) shouldBe StrandedJudgement.Twins.Intact
    StrandedJudgement.twinless(None, Some(Set("a"))) shouldBe StrandedJudgement.Twins.Unreadable
    StrandedJudgement.twinless(Some(Set("a")), None) shouldBe StrandedJudgement.Twins.Unreadable
  }
}
