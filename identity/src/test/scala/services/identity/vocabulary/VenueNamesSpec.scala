package services.identity.vocabulary

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How [[VenueNames]] folds a name's letters before hashing them (its readings of a text: `CastEvidenceSpec`). */
class VenueNamesSpec extends AnyFlatSpec with Matchers {

  "A venue name's letter" should "fold below U+0250 to the one letter deburr and lower case give it" in {
    // every code of the table folds to ONE char, so the table needs no fallback for a longer fold
    (0 until 0x250).map(_.toChar).filterNot { c =>
      VenueNames.fold(c).toString == tools.TextNormalization.deburr(c.toString).toLowerCase(java.util.Locale.ROOT)
    } shouldBe empty
  }

  it should "only be lower-cased from U+0250 on" in {
    VenueNames.fold('Ж') shouldBe 'ж'
    VenueNames.fold('ɐ') shouldBe 'ɐ'
    VenueNames.fold('Ά') shouldBe 'ά'
  }
}
