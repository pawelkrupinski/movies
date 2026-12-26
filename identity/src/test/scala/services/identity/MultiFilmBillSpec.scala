package services.identity

import services.identity.measures.{Film, MultiFilmBill}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The words that bill several films as one programme, as prod's matched listings carry them ([[MultiFilmBill]]). */
class MultiFilmBillSpec extends AnyFlatSpec with Matchers {

  private def marker(title: String) = MultiFilmBill.marker(Seq(title))

  "A title billing several films" should "carry a marker, in every language a venue bills one in" in {
    // prod, 2026-10-06: each matched one of its films
    marker("Triple Feature: Lord of the Rings") shouldBe Some("triple feature")
    marker("The Dark Knight Trilogy") shouldBe Some("trilogy")
    marker("Maraton Horrorów") shouldBe Some("maraton")
    marker("MARATON HALLOWEEN") shouldBe Some("maraton")
    marker("Inna Mamusia - maraton") shouldBe Some("maraton")
    // Cinema City's double-feature bundle: once its waits ended (R1) it took Superman (2025) by the venues showing it
    marker("Minimaraton Superman i Supergirl") shouldBe Some("minimaraton")
    marker("Sylwestrowa noc przebojów filmowych 2026") shouldBe defined
    // U-jazdowski's block of three shorts, its card's subtitle beside its name
    marker("Obcy w domu | Blok filmów krótkometrażowych") shouldBe defined
    Seq("Double Bill: Alien + Aliens", "Doppelvorstellung: Matrix", "Sesión doble: Alien", "Programa doble Kubrick",
      "Podwójny seans: Shrek", "Trylogia Kieślowskiego", "Die Herr der Ringe-Trilogie", "Trilogía del dólar", "Kill Bill Vol. 1 & 2",
      "Der Pate Teil 1 & 2", "Back to Back: Before Sunrise", "Shorts Programme: Animation", "Kurzfilmprogramm: Animation",
      "Programa de cortos: Animación", "Pokaz shortów: Nowe kino").foreach(title => withClue(title)(marker(title) shouldBe defined))
    // a franchise's name, "Triple" after it: DE CinemaxX's marathon of Jackson's three (recording 38355584482), which a
    // 2025 film titled "English" filled by the language its bracket bills
    marker("Lord Of The Rings Triple (Extended Version - English)") shouldBe Some("triple")
    marker("Das große Herr der Ringe Triple") shouldBe Some("triple")
    // "Triple" or "Double" heading the title as its banner, a colon after it: DE Filmpalast's "Triple: Der Herr der
    // Ringe - Extended Versions" ×8 (Jackson's three back to back) took Bakshi's 1978 animation (convergence 2026-10-14)
    marker("Triple: Der Herr der Ringe - Extended Versions") shouldBe Some("triple")
    marker("Double: Dune: Part One & Part Two (DBOX)") shouldBe Some("double")
    MultiFilmBill.billsBeside(Seq("Triple: Der Herr der Ringe - Extended Versions (DBOX)"), Film("Der Herr der Ringe", year = Some(1978))) shouldBe true
    // DE recording 38355584482: a touring block of shorts and a short film day, each titled like The Who's 1979 film
    // and taken as it on IMDb's, Filmweb's and RT's agreement
    Seq("SHORTS ATTACK! THE KIDS ARE ALRIGHT", "Shorts Attack 2026: The Kids are alright", "Kurzfilmtag Oktober: The Kids Are Alright 2026",
      "Kurzfilmnacht: Animation", "Pornfilmfestival Warm Up: The more the merrier - shortfilms presented by Paulita Pappel",
      "Oscar Nominated Short Films 2026: Animation").foreach(title => withClue(title)(marker(title) shouldBe defined))
    MultiFilmBill.billsBeside(Seq("SHORTS ATTACK! THE KIDS ARE ALRIGHT"), Film("The Kids Are Alright", year = Some(1979))) shouldBe true
  }

  it should "not be read into a film's own words" in {
    // the marker alone is a film's whole title, and "&", "Part Two", "2D" bill one film
    Seq("Marathon", "Double Feature", "Trilogy", "Fast & Furious", "Romeo & Juliet", "Dune: Part Two", "Wicked: Part 1 2D",
      "Avatar 2 (2022)", "Double Indemnity", "Body Double", "Triple Frontier", "Triple 9", "Triple Threat", "The Double Life of Veronique", "Krótki film o miłości",
      "The Night Is Short, Walk on Girl", "Shorts", "Kurzfilm", "Triple 9: Extended", "Double Trouble: The Movie")
      .foreach(title => withClue(title)(marker(title) shouldBe None))
  }

  "A film whose own title carries the marker" should "be no bill of others" in {
    MultiFilmBill.billsBeside(Seq("Marathon Man"), Film("Marathon Man", year = Some(1976))) shouldBe false
    MultiFilmBill.billsBeside(Seq("Trilogy of Terror"), Film("Trilogy of Terror", year = Some(1975))) shouldBe false
    MultiFilmBill.billsBeside(Seq("Shorts 3D"), Film("Shorts", year = Some(2009))) shouldBe false
    MultiFilmBill.billsBeside(Seq("The Lehman Trilogy"), Film("National Theatre Live: The Lehman Trilogy")) shouldBe false
    MultiFilmBill.billsBeside(Seq("SB19 Wakas at Simula: The Trilogy Concert Finale"),
      Film("SB19 Wakas at Simula: The Trilogy Concert Finale")) shouldBe false
    // an alternative title is not the film's own: "Whistle" is filed under "Maraton horrorów"
    MultiFilmBill.billsBeside(Seq("Maraton Horrorów"), Film("Dźwięk śmierci", Some("Whistle"), Seq("Maraton horrorów"))) shouldBe true
    MultiFilmBill.billsBeside(Seq("Triple Feature: Lord of the Rings"), Film("The Lord of the Rings: The Return of the King")) shouldBe true
    MultiFilmBill.billsBeside(Seq("The Dark Knight Trilogy"), Film("The Dark Knight")) shouldBe true
    MultiFilmBill.billsBeside(Seq("Lord Of The Rings Triple (Extended Version - English)"), Film("English", year = Some(2025))) shouldBe true
  }

  "a bare title" should "bill two whole works only when what it joins names no event" in {
    MultiFilmBill.billsTwoWholeWorksIn("The Gruffalo + The Gruffalo's Child") shouldBe true
    MultiFilmBill.billsTwoWholeWorksIn("The Lion in Winter + Live Organ") shouldBe false
    MultiFilmBill.billsTwoWholeWorksIn("Riverwoods + Q&A") shouldBe false
    MultiFilmBill.billsTwoWholeWorksIn("Lalka (AD + CC)") shouldBe false
    MultiFilmBill.billsTwoWholeWorksIn("Lalka") shouldBe false
  }
}
