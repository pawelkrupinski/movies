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

  "An empty set of venue names" should "be the one shared None however it is made: a corpus holds one per listing" in {
    VenueNames.of(Nil) should be theSameInstanceAs VenueNames.None
    VenueNames.of(Seq("una historia anti-bélica de amor")) should be theSameInstanceAs VenueNames.None
    VenueNames.ofHashes(Nil) should be theSameInstanceAs VenueNames.None
    val named = VenueNames.of(Seq("Gong Li and He Saifei"))
    (named -- named) should be theSameInstanceAs VenueNames.None
  }

  "Venue names" should "equal only a set of their own kind holding the same hashes" in {
    val named = VenueNames.of(Seq("Gong Li and He Saifei"))
    named shouldBe VenueNames.ofHashes(named.hashes)
    named should not be VenueNames.of(Seq("Tilda Swinton"))
    // the wrong kind of set, or no set at all, is never equal, even over the same hashes
    named.equals(ProseWords.ofHashes(named.hashes)) shouldBe false
    named.equals("Gong Li and He Saifei") shouldBe false
  }

  "Venue names" should "be made again from the hashes a stored record keeps of them" in {
    val named = VenueNames.of(Seq("Gong Li and He Saifei"))
    VenueNames.ofHashes(named.hashes) shouldBe named
    VenueNames.ofHashes(named.hashes.reverse ++ named.hashes) shouldBe named
  }
}
