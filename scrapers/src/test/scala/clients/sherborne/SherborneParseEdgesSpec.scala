package clients.sherborne

import java.time.LocalDate

import clients.tools.FixtureFile
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.SherborneCinemaParser

/** Mutation-targeted edges of [[SherborneCinemaParser]]: the recorded programme and film-info pages with one value cut
 *  or edited (a relative poster link, a zero or unknown running time, a booking link behind another anchor, the
 *  synopsis's first line gone, two directors joined by "&"), and the credits each recorded film carries. */
class SherborneParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {
  private val Dir       = "test/resources/fixtures/sherborne/www.sherbornecinema.co.uk"
  private val Programme = FixtureFile.read(s"$Dir/programme.html")
  private val FilmInfo  = FixtureFile.read(s"$Dir/film-info.html")
  private val Today     = LocalDate.of(2026, 12, 4)

  private def films(programme: String = Programme, filmInfo: String = FilmInfo): Seq[CinemaMovie] =
    SherborneCinemaParser.films(programme, filmInfo, UkRoster("SherborneCinemaGloucester"), Today)

  private def film(rows: Seq[CinemaMovie], title: String): CinemaMovie = rows.find(_.movie.title == title).value

  private val Hexed = "HEXED (PG) 109 mins</h2><p><b><i></i></b><strong><em></em></strong><i><strong>STARTING FRIDAY 11TH DECEMBER</strong></i><br>"

  "SherborneCinemaParser" should "carry each recorded film's page, credits and trailer exactly" in {
    val rows = films()
    rows.map(_.filmUrl).toSet shouldBe Set(Some("https://www.sherbornecinema.co.uk/film-info"))
    val hexed = film(rows, "Hexed")
    hexed.director shouldBe Seq("Jason Hand", "Fawn Veerasunthorn", "Josie Trinidad")
    hexed.cast shouldBe Seq("Kathy Najimy", "Dan Stevens", "Randall Park")
    hexed.synopsis shouldBe Some("STARTING FRIDAY 11TH DECEMBER")
    hexed.trailerUrl shouldBe Some("https://www.youtube.com/embed/KXO21xZdUaM")
    val ebenezer = film(rows, "Ebenezer")
    ebenezer.director shouldBe Seq("Ti West")
    ebenezer.cast shouldBe Seq("Johnny Depp", "Rupert Grint", "Ian McKellen", "Daisy Ridley", "Sam Clafin")
    // a film the film-info page does not list carries none of it
    val shaun = film(rows, "Shaun the sheep")
    (shaun.director, shaun.cast, shaun.synopsis, shaun.trailerUrl) shouldBe ((Nil, Nil, None, None))
  }

  it should "take the synopsis from the first prose line, without the trailing BOOK NOW, once the date line is gone" in {
    film(films(filmInfo = FilmInfo.replace(Hexed, "HEXED (PG) 109 mins</h2><p>")), "Hexed").synopsis.value should
      (startWith("An awkward teen") and endWith("hidden magical realm"))
  }

  it should "split two directors joined by '&' and keep the comma-separated ones" in {
    val edited = FilmInfo.replace("Director: Jason Hand, Fawn Veerasunthorn, Josie Trinidad", "Director: Jason Hand & Fawn Veerasunthorn, Josie Trinidad")
    film(films(filmInfo = edited), "Hexed").director shouldBe Seq("Jason Hand", "Fawn Veerasunthorn", "Josie Trinidad")
  }

  it should "match a film-info heading to its programme title through punctuation and case" in {
    val edited = FilmInfo.replace("HEXED (PG) 109 mins</h2>", "He-xed! (PG) 109 mins</h2>")
    film(films(programme = Programme.replace("HEXED (PG) 109 mins", "HE XED (PG) 109 mins"), filmInfo = edited), "He xed").director should not be empty
  }

  it should "resolve a relative poster link against the programme page" in {
    val edited = Programme.replace("https://secure.toolkitfiles.co.uk/clients/29131/siteimages/small/Shaun.jpg", "/clients/Shaun.jpg")
    film(films(programme = edited), "Shaun the sheep").posterUrl shouldBe Some("https://www.sherbornecinema.co.uk/clients/Shaun.jpg")
  }

  it should "state no running time for a zero or unannounced one" in {
    film(films(programme = Programme.replace("SHAUN THE SHEEP (U) 80 mins", "SHAUN THE SHEEP (U) 0 mins")), "Shaun the sheep").movie.runtimeMinutes shouldBe None
    film(films(programme = Programme.replace("SHAUN THE SHEEP (U) 80 mins", "SHAUN THE SHEEP (U) Tbc mins")), "Shaun the sheep").movie.runtimeMinutes shouldBe None
  }

  it should "link the booking behind the BOOK NOW anchor, not another anchor of the slot" in {
    val edited = Programme.replace("&nbsp; HEXED (PG) 109 mins", "<a href=\"https://example.org/more\"></a>&nbsp; HEXED (PG) 109 mins")
    film(films(programme = edited), "Hexed").showtimes.flatMap(_.bookingUrl).head shouldBe "https://www.ticketsource.com/sherborne-cinema/hexed-pg-109-mins/e-gmaqyyv"
  }

  it should "refuse a programme with no day panels, naming the site change" in {
    val failure = intercept[IllegalArgumentException](films(programme = "<html><body><p>closed</p></body></html>"))
    failure.getMessage should include("the Sherborne's programme has no panels — the site changed")
  }

  it should "skip a writers line ahead of the synopsis, as it skips a director or an actors line" in {
    val withWriters = FilmInfo.replace(Hexed, Hexed.replace("<p>", "<p>Writers: Jane Doe, John Roe<br>"))
    film(films(filmInfo = withWriters), "Hexed").synopsis shouldBe Some("STARTING FRIDAY 11TH DECEMBER")
  }

  it should "match a film-info page to a listed title by its words, never by its letters run together" in {
    val hyphenated = FilmInfo.replace("HEXED (PG)", "HEX-ED (PG)")
    val hexed      = film(films(filmInfo = hyphenated), "Hexed")
    (hexed.director, hexed.cast, hexed.synopsis) shouldBe ((Nil, Nil, None))
  }
}
