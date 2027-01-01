package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The line shapes [[VenueCredits]] reads, each copied from a real venue's event page (the recorded
 *  pages themselves are replayed in Bilety24EventPageCreditsSpec and KinoKreskaClientSpec). */
class VenueCreditsSpec extends AnyFlatSpec with Matchers {

  "VenueCredits" should "read credits a venue joined with semicolons (CK Lublin)" in {
    val detail = VenueCredits.parse(Seq(
      "reżyseria: Łukasz Witt-Michałowski; scenariusz: Dariusz Jeż, Grzegorz Kondrasiuk; obsada: Przemysław Buksiński, Dariusz Jeż, Jarosław Tomica"))
    detail.director shouldBe Seq("Łukasz Witt-Michałowski")
    detail.cast shouldBe Seq("Przemysław Buksiński", "Dariusz Jeż", "Jarosław Tomica")
  }

  it should "not read a 'reż.' inside a sentence as a credit" in {
    VenueCredits.parse(Seq("Klasyka kina w reż. Andrzeja Wajdy, pokazywana w cyklu Re-wizje.")) shouldBe FilmDetail()
  }

  it should "read a bare 'reż.' line at the head of the description" in {
    VenueCredits.parse(Seq("reż. Maciej Kawalski")).director shouldBe Seq("Maciej Kawalski")
  }

  it should "read hours-and-minutes and apostrophe running times" in {
    VenueCredits.parse(Seq("Czas trwania: 2 godz. 42 min.")).runtimeMinutes shouldBe Some(162)
    VenueCredits.parse(Seq("Czas trwania: 119’")).runtimeMinutes shouldBe Some(119)
  }

  it should "take a production year from the production line, never from a premiere date" in {
    val detail = VenueCredits.parse(Seq("premiera: 11 września 2026 (Polska)", "produkcja: Polska"))
    detail.countries shouldBe Seq("Polska")
    detail.releaseYear shouldBe None
  }

  it should "state nothing when two lines credit different directors" in {
    VenueCredits.parse(Seq(
      "reż. Billy Wilder | USA | 1959 | 122 min | komedia",
      "reż. Joshua Logan | USA | 1956 | 94 min | komedia/dramat/romans")) shouldBe FilmDetail()
  }

  it should "pass prose through without a fact" in {
    VenueCredits.parse(Seq("Warszawa, lata 60. Kalina Jędrusik zachwyca miliony Polaków talentem.")) shouldBe FilmDetail()
    VenueCredits.statesFacts("Warszawa, lata 60.") shouldBe false
    VenueCredits.statesFacts("reż. Natxo Leuza, Hiszpania 2025, 85'") shouldBe true
  }

  // ── Edges (mutation tests) ────────────────────────────────────────────────

  it should "read a credit line of exactly the maximum length and none longer" in {
    val atLimit = "reżyseria: " + "A" * 209
    VenueCredits.parse(Seq(atLimit)).director shouldBe Seq("A" * 209)
    VenueCredits.statesFacts(atLimit) shouldBe true
    VenueCredits.parse(Seq(atLimit + "A")) shouldBe FilmDetail()
    VenueCredits.statesFacts(atLimit + "A") shouldBe false
    VenueCredits.statesFacts("") shouldBe false
  }

  it should "drop the stars bilety24 glues onto the last line" in {
    VenueCredits.parse(Seq("Czas trwania: 95 min.*******")).runtimeMinutes shouldBe Some(95)
  }

  it should "read nothing loose from a line that already states a labelled director" in {
    val detail = VenueCredits.parse(Seq("Reżyseria: Jan Kowalski | Polska 2025"))
    detail.director shouldBe Seq("Jan Kowalski")
    detail.countries shouldBe empty
    detail.releaseYear shouldBe None
  }

  it should "read a loose country beside a labelled fact, but not on a line of its own" in {
    VenueCredits.parse(Seq("Obsada: Anna Nowak | Polska")).countries shouldBe Seq("Polska")
    VenueCredits.parse(Seq("Polska")).countries shouldBe empty
  }

  it should "read a loose production line by its year or its running time" in {
    val withYear = VenueCredits.parse(Seq("Polska 2025"))
    withYear.countries   shouldBe Seq("Polska")
    withYear.releaseYear shouldBe Some(2025)
    val withRuntime = VenueCredits.parse(Seq("Polska, 95 min"))
    withRuntime.countries      shouldBe Seq("Polska")
    withRuntime.runtimeMinutes shouldBe Some(95)
    VenueCredits.parse(Seq("2025")).releaseYear shouldBe Some(2025)
    VenueCredits.parse(Seq("Opis filmu bez faktów")) shouldBe FilmDetail()
  }

  it should "read a mid-sentence 'reż.' only when the rest of its line states a runtime or a year" in {
    VenueCredits.parse(Seq("Film w reż. Jan Kowalski, 95 min")).director shouldBe Seq("Jan Kowalski")
    VenueCredits.parse(Seq("Film w reż. Jan Kowalski, 2025")).director   shouldBe Seq("Jan Kowalski")
    VenueCredits.parse(Seq("Film w reż. Jan Kowalski, Polska")).director shouldBe Seq("Jan Kowalski")
    VenueCredits.parse(Seq("Film w reż. Jan Kowalski")) shouldBe FilmDetail()
    VenueCredits.parse(Seq("reż. | Polska 2025")).director shouldBe empty
  }

  it should "strip a trailing full stop from a name and from a production piece" in {
    VenueCredits.parse(Seq("reżyseria: Jan Kowalski.")).director shouldBe Seq("Jan Kowalski")
    VenueCredits.parse(Seq("produkcja: Polska.")).countries shouldBe Seq("Polska")
  }

  it should "read no running time of zero minutes" in {
    VenueCredits.parse(Seq("Czas trwania: 0 min")).runtimeMinutes shouldBe None
    VenueCredits.parse(Seq("Czas trwania: 0’")).runtimeMinutes shouldBe None
    VenueCredits.parse(Seq("Czas trwania: 90 ’")).runtimeMinutes shouldBe Some(90)
    VenueCredits.parse(Seq("Czas trwania: 0' x")).runtimeMinutes shouldBe None
    VenueCredits.parse(Seq("Czas trwania: 90' x")).runtimeMinutes shouldBe Some(90)
  }

  "parseBlock" should "read a description element by its visual lines, paragraphs and <br> runs alike" in {
    val block = org.jsoup.Jsoup.parse("<div><p>reżyseria: Jan Kowalski<br>obsada: Anna Nowak, Piotr Wiśniewski</p><p>Czas trwania: 45 minut</p></div>").selectFirst("div")
    val detail = VenueCredits.parseBlock(block)
    detail.director shouldBe Seq("Jan Kowalski")
    detail.cast shouldBe Seq("Anna Nowak", "Piotr Wiśniewski")
    detail.runtimeMinutes shouldBe Some(45)
  }

  it should "read a credit whose line trails asterisks, and a name followed by its role in parentheses" in {
    VenueCredits.parse(Seq("reżyseria: Jan Kowalski **")).director shouldBe Seq("Jan Kowalski")
    VenueCredits.parse(Seq("reżyseria: David Lynch (scenariusz i reżyseria)")).director shouldBe Seq("David Lynch")
  }
}
