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

  "a title with a shared short word" should "share a word, though no long one nor a glued one" in {
    sharesNoWord(MeasuredListing("Abc Zzzz"), Film("Abc Qqqq")) shouldBe false
  }

  "a relay billing another work" should "need every title of the film, not one, to name a long word the listing lacks" in {
    namesAnotherWork(MeasuredListing("Exhibition on Screen: Renoir"), Film("Exhibition on Screen", alternativeTitles = Seq("Goya Paintings")),
      _ == "Exhibition on Screen") shouldBe false
  }

  "the original title relation" should "be missing from the listing without one, and from the film without a title" in {
    originalTitleRelation(None, Seq("Lalka")) shouldBe IdentityMeasures.MissingListing
    originalTitleRelation(Some("  "), Seq("Lalka")) shouldBe IdentityMeasures.MissingListing
    originalTitleRelation(Some("Lalka"), Nil) shouldBe IdentityMeasures.MissingFilm
    originalTitleRelation(Some("Lalka"), Seq("  ")) shouldBe IdentityMeasures.MissingFilm
  }

  it should "match any of the other titles by key, by one typo, in Latin letters or without its year" in {
    originalTitleRelation(Some("Lalka"), Seq("Zzzz Yyyy", "Lalka")) shouldBe Category("match")
    originalTitleRelation(Some("Mossy Beast"), Seq("Zzzz Yyyy", "Mosse Beast")) shouldBe Category("match")
    originalTitleRelation(Some("Лалка"), Seq("Zzzz Yyyy", "Lalka")) shouldBe Category("match")
    originalTitleRelation(Some("Metropolis (1927)"), Seq("Zzzz Yyyy", "Metropolis"), Some(1927)) shouldBe Category("match")
    originalTitleRelation(Some("Metropolis (1927) (2001)"), Seq("Zzzz Yyyy", "Metropolis"), Some(2001)) shouldBe Category("match")
    originalTitleRelation(Some("Metropolis (1927)"), Seq("Zzzz Yyyy", "Metropolis"), Some(1999)) should not be Category("match")
    originalTitleRelation(Some("Metropolis (1927)"), Seq("Zzzz Yyyy", "Metropolis"), None) should not be Category("match")
    originalTitleRelation(Some("Metropolis"), Seq("Zzzz Yyyy", "Metropolis"), None) shouldBe Category("match")
  }

  it should "read a decorated or a delimited spelling, and a shared long word as an overlap, a short one as none" in {
    originalTitleRelation(Some("Michael Mann's Manhunter: The Final Cut"), Seq("Manhunter")) shouldBe Category("decorated")
    originalTitleRelation(Some("Beta Xxxxxxxx"), Seq("Beta Yyyyyyyy")) shouldBe Category("overlap")
    originalTitleRelation(Some("Betaaaaa Xxxx"), Seq("Betaaaaa Yyyy")) shouldBe Category("overlap")
    originalTitleRelation(Some("Abc Xxxxxxxx"), Seq("Abc Yyyyyyyy")) shouldBe Category("disjoint")
    originalTitleRelation(Some("Beta Xxxxxxxx"), Seq("Qqqqqqqq Yyyyyyyy", "Beta Wwwwwwww")) shouldBe Category("overlap")
  }

  "the film with the venue's titles" should "be the very film where the venue published none" in {
    val film = Film("Lalka")
    withVenueTitles(film, Nil) should be theSameInstanceAs film
    withVenueTitles(film, Seq("Doll")).alternativeTitles shouldBe Seq("Doll")
  }

  "the titles learned by facts" should "name the one record a listing's director and year single out, a title no namesake carries" in {
    def listing(title: String, year: Int = 2000) = MeasuredListing(title, directors = Seq("Jan Kowalski"), year = Some(year))
    def film(title: String, year: Option[Int], directors: Seq[String] = Seq("Jan Kowalski")) = Film(title, year = year, directors = Some(directors))
    val target = TmdbId(1) -> film("Qqqq Wwww", Some(2000))
    titlesByFacts(Seq(listing("Zzzz Yyyy")), Seq(target)) shouldBe Seq(TmdbId(1) -> "Zzzz Yyyy")
    // an undated record is none its facts single out
    titlesByFacts(Seq(listing("Zzzz Yyyy")), Seq(TmdbId(1) -> film("Qqqq Wwww", None))) shouldBe empty
    // a namesake carrying the title whole, whatever its year, or dated nowhere, is its own
    titlesByFacts(Seq(listing("Zzzz Yyyy")), Seq(target, TmdbId(2) -> film("Zzzz Yyyy", Some(2000), Seq("Ann Nowak")))) shouldBe empty
    titlesByFacts(Seq(listing("Zzzz Yyyy")), Seq(target, TmdbId(2) -> film("Zzzz Yyyy", None, Seq("Ann Nowak")))) shouldBe empty
    // one the years rule out is none
    titlesByFacts(Seq(listing("Zzzz Yyyy")), Seq(target, TmdbId(2) -> film("Zzzz Yyyy", Some(1950), Seq("Ann Nowak")))) shouldBe Seq(TmdbId(1) -> "Zzzz Yyyy")
    // years of several listings: one near the namesake's keeps it
    titlesByFacts(Seq(listing("Zzzz Yyyy"), listing("Zzzz Yyyy", 1951)), Seq(target, TmdbId(2) -> film("Zzzz Yyyy", Some(1950), Seq("Ann Nowak")))) shouldBe empty
  }

  "two films named apart" should "need every piece of one apart from every piece of the other, or some placing of them in a title" in {
    def apart(title: String, a: Film, b: Film, raw: Option[String] = None) = namedApart(MeasuredListing(title, rawTitle = raw), a, b)
    apart("Alpha / Beta Gamma", Film("Alpha", alternativeTitles = Seq("Beta Gamma")), Film("Beta Gamma")) shouldBe false
    apart("Beta Gamma / Delta", Film("Beta Gamma"), Film("Beta Gamma", alternativeTitles = Seq("Delta"))) shouldBe false
    apart("Ab Cd + Ab Cd", Film("Ab Cd"), Film("Ab Cd")) shouldBe true
    apart("The Gruffalo + The Gruffalo's Child", Film("The Gruffalo"), Film("The Gruffalo's Child"), raw = Some("Zzzz")) shouldBe true
  }

  "the titles learned by facts" should "be kept off by a namesake a title relation rivals, whose year is no ground for it" in {
    def listing = MeasuredListing("Zzzz Yyyy", directors = Seq("Jan Kowalski"), year = Some(2000))
    val target = TmdbId(1) -> Film("Qqqq Wwww", year = Some(2000), directors = Some(Seq("Jan Kowalski")))
    def rival(year: Option[Int]) = TmdbId(2) -> Film("Hhhh Jjjj", year = year, alternativeTitles = Seq("Zzzz Yyyy"), directors = Some(Seq("Ann Nowak")))
    titlesByFacts(Seq(listing), Seq(target, rival(Some(2000)))) shouldBe empty
    titlesByFacts(Seq(listing), Seq(target, rival(None))) shouldBe empty
    titlesByFacts(Seq(listing), Seq(target, rival(Some(1950)))) shouldBe Seq(TmdbId(1) -> "Zzzz Yyyy")
  }
}
