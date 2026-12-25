package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.RegexText.rx

/** `rx` reads its pattern as `raw"...".r` does: no escape processing, its pieces spliced in as written. */
class RegexTextSpec extends AnyFlatSpec with Matchers {

  private val Clock = """(\d{1,2}):(\d{2})"""

  "rx" should "build the same pattern raw interpolation did, escapes and pieces as written" in {
    val pattern = rx"""^godz\.\s*$Clock\s+(.+)$$"""
    pattern.regex shouldBe """^godz\.\s*(\d{1,2}):(\d{2})\s+(.+)$"""
    pattern.findFirstMatchIn("godz. 19:30 Diuna").map(m => (m.group(1), m.group(2), m.group(3))) shouldBe Some(("19", "30", "Diuna"))
  }

  it should "read a pattern with no pieces, and one ending in a piece" in {
    rx"(\d{4})".findFirstIn("rok 2026").shouldBe(Some("2026"))
    rx"""at $Clock""".regex shouldBe """at (\d{1,2}):(\d{2})"""
  }
}
