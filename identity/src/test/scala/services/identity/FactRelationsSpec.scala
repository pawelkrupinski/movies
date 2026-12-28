package services.identity

import services.identity.measures.FactRelations
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The one yes/no reading of two sides' published years and directors the agreement, broadcast join, corrections and
 *  measures share ([[FactRelations]]). */
class FactRelationsSpec extends AnyFlatSpec with Matchers {

  "two years" should "be near within one year, and apart only when both are stated and are not" in {
    FactRelations.yearsNear(2025, 2026) shouldBe true
    FactRelations.yearsNear(2024, 2026) shouldBe false
    FactRelations.yearsAgree(Some(2025), Some(2026)) shouldBe true
    FactRelations.yearsApart(Some(2024), Some(2026)) shouldBe true
    FactRelations.yearsApart(None, Some(2026)) shouldBe false
    FactRelations.yearsAgree(None, Some(2026)) shouldBe false
    FactRelations.nearDelta(-1.0) shouldBe true
    FactRelations.nearDelta(2.0) shouldBe false
  }

  "two credits" should "be the same person, or other people, only when both name someone" in {
    FactRelations.samePerson(Seq("Jungjae HA"), Seq("Ha Jung-jae")) shouldBe true
    FactRelations.samePerson(Nil, Seq("Ha Jung-jae")) shouldBe false
    FactRelations.otherPerson(Seq("Agnieszka Holland"), Seq("Andrzej Wajda")) shouldBe true
    FactRelations.otherPerson(Nil, Seq("Andrzej Wajda")) shouldBe false
  }

  "other people" should "share no name's stem, read across scripts too" in {
    FactRelations.otherPeople(Seq("Agnieszka Holland"), Seq("Andrzej Wajda")) shouldBe true
    // a respelling sharing a stem is no other person
    FactRelations.otherPeople(Seq("Simona Risi"), Seq("Simona Lina Risi")) shouldBe false
    // names in two scripts, transliterated: another person where they share no stem, the same one where they do
    FactRelations.otherPeople(Seq("Kira Muratova"), Seq("Андрей Тарковский")) shouldBe true
    FactRelations.otherPeople(Seq("Andrei Tarkovsky"), Seq("Андрей Тарковский")) shouldBe false
  }

  "a director in another spelling" should "be the same person across alphabets and transliterations, never another one" in {
    FactRelations.samePersonInAnySpelling("Andrei Tarkovsky", "Andrei Tarkovsky") shouldBe true
    FactRelations.samePersonInAnySpelling("Jungjae HA", "Ha Jung-jae") shouldBe true
    FactRelations.samePersonInAnySpelling("Konchalovsky", "Konczałowski") shouldBe true
    FactRelations.samePersonInAnySpelling("Agnieszka Holland", "Andrzej Wajda") shouldBe false
    FactRelations.spellingKey("Kontschalowski") shouldBe FactRelations.spellingKey("Konchalovsky")
  }

  "a name's spelling key" should "drop its apostrophes and soft signs" in {
    FactRelations.spellingKey("O'Brien") shouldBe "obrien"
    FactRelations.spellingKey("Olʹga") shouldBe "olga"
  }

  "a credit's name stems" should "be its words of four letters or more, cut to four" in {
    FactRelations.namePrefixes(Seq("Wong Kar Wai", "Andrzej Wajda")) shouldBe Set("wong", "andr", "wajd")
  }
}
