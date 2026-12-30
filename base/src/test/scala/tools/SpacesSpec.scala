package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.Spaces.{isSpace, trimmed, withPlainSpaces}

class SpacesSpec extends AnyFlatSpec with Matchers {

  "isSpace" should "hold for an ASCII whitespace and for a space separator Java's whitespace test leaves out" in {
    isSpace(' ') shouldBe true
    isSpace('\n') shouldBe true
    isSpace('\u00a0') shouldBe true // no-break space: isSpaceChar only
    isSpace('\u001c') shouldBe true // file separator: isWhitespace only
    isSpace('a') shouldBe false
  }

  "trimmed" should "cut leading and trailing spaces, no-break ones included, and keep the inside" in {
    "\u00a0 Digger\u00a0 (15) \u202f".trimmed shouldBe "Digger\u00a0 (15)"
    "x".trimmed shouldBe "x"
    "  x".trimmed shouldBe "x"
    "x  ".trimmed shouldBe "x"
  }

  it should "make a text of only spaces, or an empty one, empty" in {
    "\u00a0\u2007 \u202f".trimmed shouldBe ""
    "".trimmed shouldBe ""
  }

  "withPlainSpaces" should "turn each space separator into ' ', keeping the length and the other characters" in {
    "a\u00a0b\u2007c\u202fd e\tf".withPlainSpaces shouldBe "a b c d e\tf"
    "abc".withPlainSpaces shouldBe "abc"
  }
}
