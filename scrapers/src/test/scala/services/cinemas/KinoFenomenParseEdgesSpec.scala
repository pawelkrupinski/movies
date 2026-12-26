package services.cinemas

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.KinoFenomen
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoFenomenClient

/** Mutation-targeted edges of [[KinoFenomenClient]] over its recorded biletyna.pl pages: every field of the listing's
 *  links, and exact credits, countries, genres and synopsis lines of the recorded detail pages, with a prose line cut
 *  to the 60 / 61 characters the synopsis's threshold sits on. */
class KinoFenomenParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {
  private val Dir    = "test/resources/fixtures/kino-fenomen/iframe639.biletyna.pl/artist/view/id"
  private val Trier  = FixtureFile.read(s"$Dir/57079")
  private val Base   = "https://iframe639.biletyna.pl"
  private val client = new KinoFenomenClient(new FakeHttpFetch("kino-fenomen"), KinoFenomen)
  private lazy val fetched = client.fetch()

  "KinoFenomenClient" should "link each film's detail page and poster, and carry the screening's format tags" in {
    val ojczyzna = fetched.find(_.movie.title == "Ojczyzna").value
    ojczyzna.filmUrl shouldBe Some(s"$Base/artist/view/id/62176")
    fetched.flatMap(_.filmUrl).foreach(_ should fullyMatch regex """https://iframe639\.biletyna\.pl/artist/view/id/\d+""")
    fetched.flatMap(_.posterUrl).foreach(_ should fullyMatch regex """https://iframe639\.biletyna\.pl/file/get/.+""")
    fetched.flatMap(_.posterUrl) should not be empty
    val gwiazdy = fetched.find(_.movie.title == "Gwiazdy").value
    gwiazdy.showtimes.map(_.format).distinct should contain(List("2D", "oryginalny"))
  }

  it should "read a year after a countries run split over pipes" in {
    KinoFenomenClient.parseYear("Film | Polska | 2024") shouldBe Some(2024)
  }

  it should "read the separate-line detail page's credits, countries, genres and two synopsis paragraphs exactly" in {
    val d = KinoFenomenClient.parseDetail(Trier)
    d.director shouldBe Seq("Joachim Trier")
    d.cast shouldBe Seq("Renate Reinsve", "Stellan Skarsgard", "Inga Ibsdotter Lilleaas")
    d.countries shouldBe Seq("Norwegia", "Niemcy", "Dania", "Francja", "Szwecja", "Wlk. Brytania", "Turcja")
    d.genres shouldBe Seq("dramat")
    d.releaseYear shouldBe Some(2025)
    d.runtimeMinutes shouldBe Some(133)
    val paragraphs = d.synopsis.value.split("\n").toSeq
    paragraphs.size shouldBe 2
    paragraphs.head should startWith("Nominowany do dziewięciu Oscarów")
    paragraphs(1) should startWith("Siostry Nora")
  }

  it should "read the collapsed detail head's director, cast, countries and genre exactly" in {
    val d = KinoFenomenClient.parseDetail(FixtureFile.read(s"$Dir/23224"))
    d.director shouldBe Seq("Jim Jarmusch")
    d.cast shouldBe Seq("Johnny Depp", "Gary Farmer", "Crispin Glover")
    d.countries shouldBe Seq("USA")
    d.genres shouldBe Seq("dramat")
  }

  it should "leave a credit line out of the synopsis however long, and cut the prose at more than 60 characters" in {
    val longDirector = "reżyseria: " + Seq("Joachim Trier", "Aaaaaaaaaa Bbbbbbbbbb", "Cccccccccc Dddddddddd", "Eeeeeeeeee Ffffffffff").mkString(", ")
    longDirector.length should be > 60
    val sixty    = "a" * 60
    val sixtyOne = "b" * 61
    val edited = Trier.replace("reżyseria: Joachim Trier", longDirector)
      .replace("<p>/ Norwegia", s"<p>$sixty</p>\n<p>$sixtyOne</p>\n<p>/ Norwegia")
    val d = KinoFenomenClient.parseDetail(edited)
    d.director.mkString(", ") should startWith("Joachim Trier, Aaaaaaaaaa")
    val synopsis = d.synopsis.value
    synopsis should not include "reżyseria"
    synopsis should not include "występują"
    synopsis should not include sixty
    synopsis should include(sixtyOne)
  }
}
