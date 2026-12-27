package services.titles

import models.Country
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import tools.TextNormalization

/** The identity key of a title (`sanitize`) and the accent fold under it, stated as rules over titles
 *  drawn from Polish, German, Spanish and English letters, digits, punctuation and Roman numerals.
 *  The golden and example specs beside it hold decisions; these hold what must be true of every title. */
class TitleKeyPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val pl = TitleNormalizer.forCountry(Country.Poland)

  private val polish  = "ąćęłńóśźżĄĆĘŁŃÓŚŹŻ"
  private val german  = "äöüÄÖÜ"
  private val spanish = "áéíñúÁÉÍÑÚ"
  private val latin   = ('a' to 'z').mkString + ('A' to 'Z').mkString
  private val digits  = "0123456789"
  private val marks   = ":-.,!?'&()"

  private val genWord: Gen[String] = Gen.frequency(
    8 -> Gen.choose(1, 8).flatMap(Gen.listOfN(_, Gen.oneOf((latin + polish + german + spanish + digits).toSeq))).map(_.mkString),
    2 -> Gen.oneOf("II", "III", "IV", "VI", "IX", "ii", "iv", "2", "5", "I", "X"),
    1 -> Gen.oneOf(marks.toSeq).map(_.toString))

  private val genTitle: Gen[String] =
    Gen.choose(1, 5).flatMap(Gen.listOfN(_, genWord)).map(_.mkString(" "))

  /** Latin letters with a diacritic the fold decomposes — no `ß`, `ø`, `đ`, `ı`: it leaves those. */
  private val genFoldable: Gen[String] =
    Gen.choose(0, 12).flatMap(Gen.listOfN(_, Gen.oneOf((latin + polish + german.filterNot(_ == 'ß') + spanish + digits + " -").toSeq))).map(_.mkString)

  "sanitize" should "be idempotent: a key keys to itself" in {
    forSeeded(genTitle)(t => pl.sanitize(pl.sanitize(t)) shouldBe pl.sanitize(t))
  }

  it should "ignore case" in {
    forSeeded(genTitle)(t => pl.sanitize(t.toUpperCase(java.util.Locale.ROOT)) shouldBe pl.sanitize(t.toLowerCase(java.util.Locale.ROOT)))
  }

  it should "ignore surrounding and repeated whitespace" in {
    forSeeded(genTitle) { t =>
      pl.sanitize("  " + t + " \t") shouldBe pl.sanitize(t)
      pl.sanitize(t.replace(" ", "   ")) shouldBe pl.sanitize(t)
    }
  }

  it should "keep only lower-case letters and digits" in {
    forSeeded(genTitle)(t => pl.sanitize(t) should fullyMatch regex "[\\p{L}\\p{N}]*")
    forSeeded(genTitle)(t => pl.sanitize(t) shouldBe pl.sanitize(t).toLowerCase(java.util.Locale.ROOT))
  }

  "deburr" should "fold to ASCII and fold again to itself, whatever the Latin accents" in {
    forSeeded(genFoldable) { s =>
      val folded = TextNormalization.deburr(s)
      folded.forall(_ < '\u0080') shouldBe true
      TextNormalization.deburr(folded) shouldBe folded
    }
  }

  it should "map ł and Ł to l, and leave an ASCII string alone" in {
    forSeeded(genFoldable) { s =>
      TextNormalization.deburr(s + "łŁ") shouldBe TextNormalization.deburr(s) + "ll"
      val ascii = s.filter(_ < '\u0080')
      TextNormalization.deburr(ascii) shouldBe ascii
    }
  }

  "stripPunct and strippedKey" should "be the same fold with or without accents, and idempotent" in {
    forSeeded(genFoldable) { s =>
      TitleText.stripPunct(s) should fullyMatch regex "[a-z0-9]*"
      TitleText.stripPunct(TitleText.stripPunct(s)) shouldBe TitleText.stripPunct(s)
      TitleText.strippedKey(TitleText.strippedKey(s)) shouldBe TitleText.strippedKey(s)
      TitleText.strippedKey(TextNormalization.deburr(s)) shouldBe TitleText.strippedKey(s)
    }
  }

  "alphanumericFold" should "keep only ASCII letters and digits, whatever the case or accents, and fold again to itself" in {
    forSeeded(genFoldable) { s =>
      val fold = TextNormalization.alphanumericFold(s)
      fold should fullyMatch regex "[a-z0-9]*"
      TextNormalization.alphanumericFold(fold) shouldBe fold
      TextNormalization.alphanumericFold(s.toUpperCase(java.util.Locale.ROOT)) shouldBe fold
    }
  }
}
