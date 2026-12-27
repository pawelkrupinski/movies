package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The edges of the title-shape measures: which of several titles, parts, series or directors decides, and what a
 *  billing's closing year, quotes and case change cut. */
class TitleShapeMeasuresEdgesSpec extends AnyFlatSpec with Matchers {
  import TitleShapeMeasures.*

  private val twoParts = MeasuredListing("Das indische Grabmal (Teil 1, Die Sendung des Yoghi)",
    rawTitle = Some("Das indische Grabmal (Teil 2, Der Tiger von Eschnapur)"))
  private val lotr = MeasuredListing("Der Herr der Ringe 2 (Extended Version)", originalTitle = Some("The Lord of the Rings: The Two Towers"))

  "a listing's numbered parts" should "be another film's only when every part's subtitle shares no word with the film's titles" in {
    titlesAnotherPart(twoParts, Film("Das indische Grabmal")) shouldBe true
    titlesAnotherPart(twoParts, Film("Das indische Grabmal", alternativeTitles = Seq("Der Tiger von Eschnapur"))) shouldBe false
    titlesAnotherPart(twoParts, Film("Das indische Grabmal", alternativeTitles = Seq("Yoghi"))) shouldBe false
    val one = MeasuredListing("Das indische Grabmal (Teil 1, Die Sendung des Yoghi)")
    titlesAnotherPart(one, Film("Das indische Grabmal")) shouldBe true
    titlesAnotherPart(one, Film("Das indische Grabmal Yoghi")) shouldBe false
  }

  "a numbered instalment" should "be another one's when the original title's subtitle shares no word with the film and no title of its own numbers it" in {
    numbersAnotherSubtitle(lotr, Film("Der Herr der Ringe")) shouldBe true
    numbersAnotherSubtitle(lotr, Film("Der Herr der Ringe", alternativeTitles = Seq("The Two Towers"))) shouldBe false
    numbersAnotherSubtitle(lotr, Film("Der Herr der Ringe", alternativeTitles = Seq("Towers"))) shouldBe false
    // one of the film's own titles numbers the instalment
    numbersAnotherSubtitle(lotr, Film("Der Herr der Ringe 2", originalTitle = Some("Der Herr der Ringe"))) shouldBe false
    numbersAnotherSubtitle(lotr, Film("Der Herr der Ringe", originalTitle = Some("Der Herr der Ringe 2"))) shouldBe false
    // an original title that only repeats one of the listing's own gives no subtitle
    val repeated = MeasuredListing("Der Herr der Ringe 2 (Extended Version)", rawTitle = Some("The Lord of the Rings: The Two Towers"),
      originalTitle = Some("The Lord of the Rings: The Two Towers"))
    numbersAnotherSubtitle(repeated, Film("Der Herr der Ringe")) shouldBe false
  }

  "an annual series' edition" should "be another year's when the film's own titles close the series with a year other than the listing's" in {
    def dates(listing: MeasuredListing, film: Film) = datesAnotherEdition(listing, film)
    val club = "Disney Jr Cinema Club"
    dates(MeasuredListing(s"$club 2026"), Film(s"$club 2025")) shouldBe true
    dates(MeasuredListing(s"$club 2026"), Film(s"$club 2025", year = Some(2025))) shouldBe true
    dates(MeasuredListing(s"$club 2026"), Film(s"$club 2026")) shouldBe false
    // every series the listing closes with a year must be one the film files
    dates(MeasuredListing(s"$club 2026", rawTitle = Some("Zzzz Club 2026")), Film(s"$club 2025")) shouldBe false
    // a year stated beside the series' name dates a later edition than the earliest filed, and none of its own
    dates(MeasuredListing(club, year = Some(2026)), Film(s"$club 2025")) shouldBe true
    dates(MeasuredListing(club, year = Some(2025)), Film(s"$club 2025")) shouldBe false
    dates(MeasuredListing(club, year = Some(2024)), Film(s"$club 2025")) shouldBe false
    dates(MeasuredListing(club, year = Some(2026)), Film(s"$club 2025", originalTitle = Some(s"$club 2026"))) shouldBe false
    dates(MeasuredListing(club, year = Some(2026)), Film(s"$club 2025", originalTitle = Some(s"$club 2027"))) shouldBe true
  }

  "a credited director" should "be the film's house when two words or more of it run inside any of the film's titles and no credited person is it" in {
    val opera = Seq("metropolitan", "opera")
    namesItsHouse("Metropolitan Opera", opera, Film("The Metropolitan Opera: Così fan tutte", originalTitle = Some("Zzzz"))) shouldBe true
    namesItsHouse("Metropolitan Opera", opera, Film("Zzzz", originalTitle = Some("The Metropolitan Opera: Così"))) shouldBe true
    namesItsHouse("Metropolitan", Seq("metropolitan"), Film("The Metropolitan Opera: Così fan tutte")) shouldBe false
    val toro = Seq("guillermo", "del", "toro")
    namesItsHouse("Guillermo del Toro", toro, Film("Guillermo del Toro's Pinocchio", directors = Some(Seq("Guillermo del Toro")))) shouldBe false
    namesItsHouse("Guillermo del Toro", toro, Film("Guillermo del Toro's Pinocchio", directors = Some(Seq("Mark Gustafson", "Guillermo del Toro")))) shouldBe false
  }

  "the capitalised tags of a billing" should "be its pieces in capitals where the billing is not, none where it is all capitals" in {
    capitalisedTags(MeasuredListing("Alim | UFF")) shouldBe Seq("UFF")
    capitalisedTags(MeasuredListing("Alim | UFF 2D")) shouldBe Seq("UFF 2D")
    capitalisedTags(MeasuredListing("KINO: LALKA")) shouldBe Nil
    capitalisedTags(MeasuredListing("DKF: Lalka")) shouldBe Nil
  }

  "the events a billing joins" should "be the joined pieces naming only an event, never one of its own titles" in {
    joinedEvents(MeasuredListing("The Assassin + Q&A")) shouldBe Set("Q&A")
    joinedEvents(MeasuredListing("The Assassin + Q&A", rawTitle = Some("The Assassin"))) shouldBe Set("Q&A")
    joinedEvents(MeasuredListing("The Assassin", rawTitle = Some("The Assassin + Q&A"))) shouldBe Set("Q&A")
    joinedEvents(MeasuredListing("The Assassin + Hamlet")) shouldBe Set.empty
    joinedEvents(MeasuredListing("The Assassin + Q&A", rawTitle = Some("Q&A"))) shouldBe Set.empty
  }

  "a film a billing names only by its joined event" should "be named by the event alone" in {
    eventNamed(MeasuredListing("The Assassin + Q&A"), Film("Q & A")) shouldBe true
    eventNamed(MeasuredListing("The Assassin + Q&A"), Film("The Assassin")) shouldBe false
  }

  "the shapes of a billing" should "cut a quoted title only when none of the titles quotes two" in {
    shapes(Seq("„Alfa” Poranki")) shouldBe Seq("„Alfa” Poranki", "Alfa")
    shapes(Seq("„Alfa” Poranki", "„Beta” i „Gamma”")) shouldBe Seq("„Alfa” Poranki", "„Beta” i „Gamma”")
  }

  it should "cut a certificate note a billing runs on past, one opening the billing or written out" in {
    shapes(Seq("(Zzzz) Wicker (15) Directors Cut")) should contain ("(Zzzz) Wicker")
    shapes(Seq("Wicker - Cert 15 Directors Cut")) should contain ("Wicker")
  }

  it should "cut a screening year of 2020 to 2039 and a square-bracketed format" in {
    shapes(Seq("Ma to sens 2020")) shouldBe Seq("Ma to sens 2020", "Ma to sens")
    shapes(Seq("Ma to sens 2039")) shouldBe Seq("Ma to sens 2039", "Ma to sens")
    shapes(Seq("Ma to sens 2040")) shouldBe Seq("Ma to sens 2040")
    shapes(Seq("Ma to sens 2019")) shouldBe Seq("Ma to sens 2019")
    shapes(Seq("Vivaldi i ja [2D LEKTOR]")) shouldBe Seq("Vivaldi i ja [2D LEKTOR]", "Vivaldi i ja")
  }

  "a case change" should "split no billing whose half in capitals holds stops of its own" in {
    caseSplit("TERRA - BANGLADESZ Nieznośny ciężar życia") shouldBe Nil
  }

  // ── what the first mutation run left standing (2026-12-27) ──────────────────────────────────────────────────────────

  "a numbered instalment's subtitle" should "be the film's when ANY of its words is a word of the film's titles" in {
    val smaug = MeasuredListing("Der Herr der Ringe 2", originalTitle = Some("The Lord of the Rings: Desolation Smaug"))
    numbersAnotherSubtitle(smaug, Film("Der Herr der Ringe")) shouldBe true
    numbersAnotherSubtitle(smaug, Film("Der Herr der Ringe", alternativeTitles = Seq("Smaug"))) shouldBe false
  }

  "the capitalised tags" should "hold a piece with no letter that the other title bills" in {
    capitalisedTags(MeasuredListing("2026 - Cert 15")) shouldBe Nil
  }

  "a film named by an event" should "need every naming piece to be one of the joined events, and any one event to be enough" in {
    val two = MeasuredListing("The Assassin + Q&A", rawTitle = Some("The Assassin + Interval"))
    joinedEvents(two) shouldBe Set("Q&A", "Interval")
    eventNamed(two, Film("Q & A")) shouldBe true
    eventNamed(MeasuredListing("The Assassin + Q&A"), Film("The Assassin", alternativeTitles = Seq("Q & A"))) shouldBe false
  }

  "an event" should "be named by one of the words alone, a side event of them" in {
    namesAnEvent(Seq("panel", "zzzz")) shouldBe true
    namesAnEvent(Seq("zzzz", "yyyy")) shouldBe false
  }

  "the quotes of the titles" should "bar the cut of a title when ANY other title quotes three works" in {
    shapes(Seq("„Alfa” „Beta” „Gamma”", "„Delta” Poranki")) shouldBe Seq("„Alfa” „Beta” „Gamma”", "„Delta” Poranki")
  }

  "the edition a billing closes on" should "be cut at the first stop whose tail is the edition's, whatever stops come after" in {
    shapes(Seq("Dune: Restored: Cut")) should contain ("Dune")
    shapes(Seq("Foo: Bar: The Restored Cut")) should contain ("Foo: Bar")
    shapes(Seq("Foo - Bar - The Restored Cut")) should contain ("Foo - Bar")
    shapes(Seq("Dune - Restored - Cut")) should contain ("Dune")
    shapes(Seq("Dune – Restored – Cut")) should contain ("Dune")
    shapes(Seq("Dune — Restored — Cut")) should contain ("Dune")
    shapes(Seq("Dune: Cut: Restored: Cut")) should not contain "Dune: Cut: Restored"
    shapes(Seq(": Foo: Restored Cut")) should contain (": Foo")
  }

  "a case change" should "split a run of capitals a word with no letter carries on" in {
    caseSplit("Lalka DZIEŃ KINA 2 POLSKIEGO") should not be empty
  }

  it should "not carry a run of capitals on with a lower-case word of letters, nor split off a lone capital letter closing the billing" in {
    caseSplit("Lalka. DZIEŃ KINA POLSKIEGO W") shouldBe Nil
  }

  it should "split only a run of two words in capitals that a word in lower case follows" in {
    caseSplit("Lalka. DZIEŃ 2") shouldBe Nil
    caseSplit("II DZIEŃ KINA") shouldBe Nil
    caseSplit("Lalka. DZIEŃ KINA 4K") shouldBe Nil
  }

  it should "split only at a stop that is a sentence's, an unspaced dash, or none" in {
    caseSplit("Lalka. - DZIEŃ KINA POLSKIEGO") shouldBe Nil
    caseSplit("Lalka-.DZIEŃ KINA POLSKIEGO") shouldBe Nil
  }

  it should "split no billing whose head leaves a bracket open" in {
    caseSplit("Pasta (Bar x. DZIEŃ KINA POLSKIEGO") shouldBe Nil
    caseSplit("Pasta [Bar x. DZIEŃ KINA POLSKIEGO") shouldBe Nil
    caseSplit("Pasta (Bar) x. DZIEŃ KINA POLSKIEGO") shouldBe Seq("Pasta (Bar) x", "DZIEŃ KINA POLSKIEGO")
    caseSplit("Pasta [Bar] x. DZIEŃ KINA POLSKIEGO") shouldBe Seq("Pasta [Bar] x", "DZIEŃ KINA POLSKIEGO")
  }

  it should "bar a half whose every word of two letters or more is billed around a film, a lone letter aside" in {
    caseSplit("Pasta e basta SPECIAL Z ANNIVERSARY") shouldBe Nil
  }

  "a title's certificate note" should "cut the title only where something follows it" in {
    shapes(Seq("Wicker (15) 105 mins")) should contain ("Wicker")
    shapes(Seq("2 (15) Wicker")) should not contain "2"
  }

  "a long billing quoting one title" should "be cut to it at ten words around the quote, counting words of two letters or more, split by a space" in {
    val nine = "aa bb cc dd ee ff gg hh ii"
    shapes(Seq(s"$nine „Alfa” z")) shouldBe Seq(s"$nine „Alfa” z")
    shapes(Seq(s"$nine jj „Alfa”")) should contain ("Alfa")
    shapes(Seq("aa bb cc dd ee„Alfa”ff gg hh ii jj")) should contain ("Alfa")
    shapes(Seq(s"$nine „Alfa” „Beta”")) shouldBe Seq(s"$nine „Alfa” „Beta”")
    shapes(Seq(s"$nine jj „Alfa”", "„Gamma” „Delta”")) shouldBe Seq(s"$nine jj „Alfa”", "„Gamma” „Delta”")
    shapes(Seq(s"$nine jj „Alfa” „Beta”", "„Gamma” „Delta”")) shouldBe Seq(s"$nine jj „Alfa” „Beta”", "„Gamma” „Delta”")
  }

  "two titles a typo apart" should "be of two words or more, the word differing wherever it stands, each of five letters or more and neither a number" in {
    oneTypoApart(Seq("pradhama", "drishtiya"), Seq("pradhama", "drishtiyo")) shouldBe true
    oneTypoApart(Seq("mossy", "beast"), Seq("mosse", "beast")) shouldBe true
    oneTypoApart(Seq("the", "mossy"), Seq("the", "moss")) shouldBe false
    oneTypoApart(Seq("the", "moss"), Seq("the", "mossy")) shouldBe false
    oneTypoApart(Seq("the", "film1"), Seq("the", "film2")) shouldBe false
    oneTypoApart(Seq("Rocky", "XXXIV"), Seq("Rocky", "XXXIX")) shouldBe false
    oneTypoApart(Seq("Rocky", "XXXIV"), Seq("Rocky", "XXXIS")) shouldBe false
    oneTypoApart(Seq("Rocky", "XXXIS"), Seq("Rocky", "XXXIV")) shouldBe false
    oneTypoApart(Seq("the", "mosse"), Seq("the", "mossy")) shouldBe true
  }
}
