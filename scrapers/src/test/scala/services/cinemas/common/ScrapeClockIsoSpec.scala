package services.cinemas.common

import java.time.{LocalDate, LocalTime}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ScrapeClockIsoSpec extends AnyFlatSpec with Matchers {
  "ScrapeClock.isoDate" should "read an ISO day and refuse anything else" in {
    ScrapeClock.isoDate("2026-08-30") shouldBe Some(LocalDate.of(2026, 8, 30))
    ScrapeClock.isoDate("30.08.2026") shouldBe None
  }

  "ScrapeClock.isoTime" should "read an ISO time and refuse anything else" in {
    ScrapeClock.isoTime("19:30") shouldBe Some(LocalTime.of(19, 30))
    ScrapeClock.isoTime("19:30:15") shouldBe Some(LocalTime.of(19, 30, 15))
    ScrapeClock.isoTime("7pm") shouldBe None
    ScrapeClock.isoTime("25:00") shouldBe None
  }
}
