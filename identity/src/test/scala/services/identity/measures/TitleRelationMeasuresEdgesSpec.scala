package services.identity.measures

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import Measure.Category

/** The edges of the title relations: which of the listing's titles and the film's titles decide, how short a word may be
 *  to count as shared, glued or misspelt, and what the venue-published titles are. */
class TitleRelationMeasuresEdgesSpec extends AnyFlatSpec with Matchers {
  import TitleRelationMeasures.*

  private def relation(l: MeasuredListing, f: Film) = titleRelation(l, f)

  "titles sharing no word" should "count a word of five letters one letter apart, and any one word of the film's titles" in {
    sharesNoWord(MeasuredListing("Lalka"), Film("Lalke")) shouldBe false
    sharesNoWord(MeasuredListing("Lalka Qqqq"), Film("Lalke Zzzz")) shouldBe false
    sharesNoWord(MeasuredListing("Zzzz"), Film("Yyyy")) shouldBe true
  }

  it should "read any of the listing's titles against any of the film's, and any word of them" in {
    sharesNoWord(MeasuredListing("Lalka", originalTitle = Some("Zzzz Yyyy")), Film("Lalka")) shouldBe false
    sharesNoWord(MeasuredListing("Zzzz Yyyy", originalTitle = Some("Lalka")), Film("Lalka")) shouldBe false
    sharesNoWord(MeasuredListing("Lalka"), Film("Lalka", alternativeTitles = Seq("Zzzz Yyyy"))) shouldBe false
    sharesNoWord(MeasuredListing("Lalka Dolly"), Film("Lalka")) shouldBe false
  }

  it should "find a word of four letters or more run together inside the other title, either way" in {
    sharesNoWord(MeasuredListing("Abcd"), Film("Zzabcdzz")) shouldBe false
    sharesNoWord(MeasuredListing("Zzabcdzz"), Film("Abcd")) shouldBe false
    sharesNoWord(MeasuredListing("Abcdefg"), Film("Zzabcdefgzz")) shouldBe false
    sharesNoWord(MeasuredListing("Zzabcdefgzz"), Film("Abcdefg")) shouldBe false
    sharesNoWord(MeasuredListing("Abcdefg Hhhh"), Film("Zzabcdefgzz")) shouldBe false
    sharesNoWord(MeasuredListing("Zzabcdefgzz"), Film("Abcdefg Hhhh")) shouldBe false
    sharesNoWord(MeasuredListing("Abc"), Film("Zzabczz")) shouldBe true
  }

  "the language a venue and a film share" should "be the country's own, or a language two countries serve alike" in {
    sharesLanguage("PL", "PL") shouldBe true
    sharesLanguage("XX", "XX") shouldBe true
    sharesLanguage("GB", "US") shouldBe true
    sharesLanguage("PL", "DE") shouldBe false
    sharesLanguage("XX", "PL") shouldBe false
    sharesLanguage("PL", "XX") shouldBe false
  }

  "a title relation" should "read any of the listing's own titles against any of the film's" in {
    relation(MeasuredListing("Lalka Qq", rawTitle = Some("Zzzz")), Film("Lalka Dolly")) shouldBe Category("overlap")
    relation(MeasuredListing("Mossy Beast", rawTitle = Some("Zzzz Yyyy")), Film("Mosse Beast")) shouldBe Category("exact")
    relation(MeasuredListing("It", rawTitle = Some("Zzzz")), Film("It Ends with Us")) shouldBe Category("fragment")
  }

  it should "spell alike in Latin letters, with an ampersand, a sharp s or a numbered part, whichever of the listing's titles does" in {
    relation(MeasuredListing("Лалка", rawTitle = Some("Zzzz")), Film("Lalka")) shouldBe Category("exact")
    relation(MeasuredListing("Tom & Jerry", rawTitle = Some("Zzzz")), Film("Tom and Jerry")) shouldBe Category("exact")
    relation(MeasuredListing("Strasse", rawTitle = Some("Zzzz")), Film("Straße")) shouldBe Category("exact")
    relation(MeasuredListing("Diuna: część 3", rawTitle = Some("Zzzz")), Film("Diuna: Część trzecia")) shouldBe Category("exact")
  }

  it should "name a film by its title without the article the venue dropped, three words left at least" in {
    relation(MeasuredListing("Brides of Dracula Girls", rawTitle = Some("Zzzz")), Film("The Brides of Dracula Girls")) shouldBe Category("exact")
    relation(MeasuredListing("Brides of Dracula"), Film("The Brides of Dracula")) shouldBe Category("exact")
    relation(MeasuredListing("Spookies"), Film("The Spookies")) should not be Category("exact")
  }

  it should "call a shape one typo from any of the film's titles a segment" in {
    relation(MeasuredListing("Pradhama Drishtiya Kuttakkar (Malayalam)"), Film("Zzzz Yyyy", alternativeTitles = Seq("Pradhama Drishtya Kuttakkar"))) shouldBe Category("segment")
  }

  "a relay billing another work" should "be one whose banner is a relay's, whose work shares no word with the film, and whose every title names a long word the listing lacks" in {
    def another(l: String, f: Film) = namesAnotherWork(MeasuredListing(l), f, _ == "Exhibition on Screen")
    another("Exhibition on Screen: Renoir und die Liebe", Film("Exhibition On Screen: Frida Kahlo")) shouldBe true
    another("Exhibition on Screen: Renoir", Film("Exhibition On Screen: Goya")) shouldBe true
    another("Exhibition on Screen: Renoir", Film("Exhibition On Screen: Ab")) shouldBe false
    another("Exhibition on Screen: Renoir", Film("Exhibition On Screen: Frida Kahlo", alternativeTitles = Seq("Exhibition On Screen Renoir"))) shouldBe false
    another("Exhibition on Screen: Renoir", Film("Exhibition On Screen: Renoir Kahlo")) shouldBe false
  }

  "the titles venues publish" should "be the smallest spelling of a title whose one original names one record, none for an original that is the title" in {
    val films = Seq(TmdbId(1) -> Film("Pressure"))
    venueTitles(Seq(MeasuredListing("Niebo nad Normandią", originalTitle = Some("Pressure"))), films) shouldBe Map(TmdbId(1) -> Seq("Niebo nad Normandią"))
    venueTitles(Seq(MeasuredListing("Niebo nad Normandią", originalTitle = Some("Pressure")),
      MeasuredListing("Niebo Nad Normandia", originalTitle = Some("Pressure"))), films) shouldBe Map(TmdbId(1) -> Seq("Niebo Nad Normandia"))
    venueTitles(Seq(MeasuredListing("Niebo Nad Normandia", originalTitle = Some("Pressure")),
      MeasuredListing("Niebo nad Normandią", originalTitle = Some("Pressure"))), films) shouldBe Map(TmdbId(1) -> Seq("Niebo Nad Normandia"))
    venueTitles(Seq(MeasuredListing("Pressure", originalTitle = Some("Pressure"))), films) shouldBe empty
    venueTitles(Seq(MeasuredListing("!!!", originalTitle = Some("Pressure")), MeasuredListing("Niebo", originalTitle = Some("!!!"))), films) shouldBe empty
  }
}
