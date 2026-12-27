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
}
