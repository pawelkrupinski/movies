package tools

import java.time.{LocalDate, MonthDay}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** "Not a date" is an answer; a bug in the read is not swallowed with it (CLAUDE.md, "Errors are seen, calls are total"). */
class TimeValueSpec extends AnyFlatSpec with Matchers {

  "a value java.time reads" should "be had, and text or fields making none read as none" in {
    TimeValue.of(LocalDate.parse("2026-12-09")) shouldBe Some(LocalDate.of(2026, 12, 9))
    TimeValue.of(LocalDate.parse("9 grudnia")) shouldBe None
    TimeValue.of(MonthDay.of(4, 31)) shouldBe None
  }

  "anything else the read throws" should "propagate: a bug, not a date that is not there" in {
    an[IllegalStateException] should be thrownBy TimeValue.of[LocalDate](throw new IllegalStateException("a bug"))
  }
}
