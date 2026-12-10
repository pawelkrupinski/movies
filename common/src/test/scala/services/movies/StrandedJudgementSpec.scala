package services.movies

import models.FilmId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import StrandedJudgement.{Scan, Verdict}

/** The pure decisions of [[StrandedSideRows.sweep]]: no store, no scan. */
class StrandedJudgementSpec extends AnyFlatSpec with Matchers {

  "the scan decision" should "refuse when neither side read, skip when both are empty, and scan otherwise" in {
    StrandedJudgement.scan(SideFilms(None, None)) shouldBe Scan.Unreadable
    StrandedJudgement.scan(SideFilms(Some(Set.empty), Some(Set.empty))) shouldBe Scan.NoSideRows
    StrandedJudgement.scan(SideFilms(None, Some(Set(FilmId("a"))))) shouldBe Scan.Needed
  }

  "the verdict" should "refuse an incomplete or empty corpus, and convict only the films it does not hold" in {
    StrandedJudgement.judge(Set(FilmId("a")), None) shouldBe Verdict.Incomplete
    StrandedJudgement.judge(Set(FilmId("a")), Some(Set.empty)) shouldBe Verdict.Empty
    StrandedJudgement.judge(Set(FilmId("a")), Some(Set(FilmId("a"), FilmId("b")))) shouldBe Verdict.AllLive
    StrandedJudgement.judge(Set(FilmId("a"), FilmId("c")), Some(Set(FilmId("a"), FilmId("b")))) shouldBe Verdict.Stranded(Set(FilmId("c")))
  }

  "the side films" should "pool both stores' ids as candidates, an unreadable one adding none" in {
    SideFilms(Some(Set(FilmId("a"))), None).candidates shouldBe Set(FilmId("a"))
    SideFilms(Some(Set(FilmId("a"))), Some(Set(FilmId("b")))).candidates shouldBe Set(FilmId("a"), FilmId("b"))
  }

  "the twin judgement" should "convict screenings rows without a slots twin, and nothing when either read failed" in {
    StrandedJudgement.twinless(Some(Set(SideRowId("a"), SideRowId("b"))), Some(Set(SideRowId("a")))) shouldBe StrandedJudgement.Twins.Gone(Set(SideRowId("b")))
    StrandedJudgement.twinless(Some(Set(SideRowId("a"))), Some(Set(SideRowId("a"), SideRowId("z")))) shouldBe StrandedJudgement.Twins.Intact
    StrandedJudgement.twinless(None, Some(Set(SideRowId("a")))) shouldBe StrandedJudgement.Twins.Unreadable
    StrandedJudgement.twinless(Some(Set(SideRowId("a"))), None) shouldBe StrandedJudgement.Twins.Unreadable
  }
}
