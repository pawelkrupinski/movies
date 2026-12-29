package services.identity.vocabulary

import java.time.LocalDate

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The days a listing screens on: joined beside another's, compared, and written out. */
class ScreeningDaysSpec extends AnyFlatSpec with Matchers {
  private val (first, second) = (LocalDate.of(2026, 9, 27), LocalDate.of(2026, 10, 2))
  private val days   = ScreeningDays.of(Seq(second))
  private val season = ScreeningDays.ofSeason(first)

  "days beside others" should "be unknown when either is, the season alone's earliest when both are season-only, else the days" in {
    thePoint {
      (days ++ ScreeningDays.Unknown).isUnknown shouldBe true
      (ScreeningDays.Unknown ++ days).isUnknown shouldBe true
      (season ++ ScreeningDays.ofSeason(LocalDate.of(2027, 8, 1))).season shouldBe Some(2026)
      (ScreeningDays.None ++ ScreeningDays.None) shouldBe ScreeningDays.None
      (days ++ season) shouldBe days                               // a season alone beside days adds nothing
      (season ++ days) shouldBe days
      (days ++ ScreeningDays.of(Seq(first))).days shouldBe Seq(first, second)
    }
  }

  "two screening days" should "be equal by days and season, never to another kind, and print as what they hold" in {
    (days == ScreeningDays.of(Seq(second))) shouldBe true
    (days == ScreeningDays.of(Seq(first))) shouldBe false
    days.hashCode shouldBe ScreeningDays.of(Seq(second)).hashCode
    season.toString shouldBe "ScreeningDays(season 2026)"
    days.toString shouldBe "ScreeningDays(2026-10-02)"
    ScreeningDays.Unknown.toString shouldBe "ScreeningDays(unknown)"
    days.equals("2026-10-02") shouldBe false
  }
}
