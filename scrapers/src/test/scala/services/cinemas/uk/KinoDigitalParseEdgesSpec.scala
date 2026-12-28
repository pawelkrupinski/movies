package services.cinemas.uk

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

import java.time.LocalDate

/** Mutation-targeted edges of [[KinoDigitalParser]]: Kino Rye's recorded films, sessions and CMS config with one value
 *  cut or edited (a session's sales channels, format or audio, a film's title, runtime, genre), read through the parser. */
class KinoDigitalParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today    = LocalDate.of(2026, 12, 4)
  private val recorded = new FakeHttpFetch("kino-digital")
  private val api      = "https://www.kinodigital.co.uk/api"
  private val films    = recorded.get(s"$api/kino/rye/films")
  private val sessions = recorded.get(s"$api/kino/rye/sessions")
  private val config   = recorded.get(s"$api/cms/config")
  private val cinema   = UkRoster("KinoRye")

  private def read(filmsAnswer: String = films, sessionsAnswer: String = sessions): Seq[CinemaMovie] =
    KinoDigitalParser.films(filmsAnswer, sessionsAnswer, "token", cinema, today)

  /** The recorded answer with the objects whose `key` is `value` passed through `change`. */
  private def edited(answer: String, key: String, value: JsValue)(change: JsObject => JsObject): String =
    Json.stringify(JsArray(Json.parse(answer).as[Seq[JsObject]].map(o => if o.value.get(key).contains(value) then change(o) else o)))

  private def film(movies: Seq[CinemaMovie], title: String) = movies.find(_.movie.title == title).value

  private lazy val whole = read()
  private def showtimeCount(movies: Seq[CinemaMovie]) = movies.map(_.showtimes.size).sum

  private val ebenezerId = JsString("ST00002106")
  private val ebenezerSession = JsNumber(34215)   // an open, 2D, English session of the first film listed

  private def message(config: String, town: String) = intercept[IllegalArgumentException](KinoDigitalParser.siteToken(config, town)).getMessage

  "KinoDigitalParser.siteToken" should "name what the config lacks: the entry, its value or the town" in {
    KinoDigitalParser.siteToken(config, "rye") shouldBe "nrn0dm26e79wsmj1rj9yaesk6g"
    message("""{"resources":[]}""", "rye") should include("veeziSiteTokens")
    message("""{"resources":[{"entry":"veeziSiteTokens"}]}""", "rye") should (include("veeziSiteTokens") and include("no text value"))
    message(config, "elsewhere") should include("'elsewhere'")
  }

  "KinoDigitalParser.films" should "leave out an open session no channel of the site sells, and a private hire" in {
    val unsold = edited(sessions, "Id", ebenezerSession)(_ - "SalesVia")
    val hired  = edited(sessions, "Id", ebenezerSession)(_ + ("FilmFormat" -> JsString("Not a Film")))
    showtimeCount(read(sessionsAnswer = unsold)) shouldBe showtimeCount(whole) - 1
    showtimeCount(read(sessionsAnswer = hired)) shouldBe showtimeCount(whole) - 1
  }

  it should "name a 3D session, and an audio language only off English" in {
    val formats = whole.flatMap(_.showtimes).flatMap(_.format).toSet
    formats shouldBe Set("Afrikaans", "Finnish")
    def formatOf(change: JsObject => JsObject) =
      film(read(sessionsAnswer = edited(sessions, "Id", ebenezerSession)(change)), "Ebenezer").showtimes.flatMap(_.format).toSet -- formats
    formatOf(_ + ("FilmFormat" -> JsString("3D Digital"))) shouldBe Set("3D")
    formatOf(_ - "FilmFormat") shouldBe Set.empty
    formatOf(_ + ("AudioLanguage" -> JsString("Hindi"))) shouldBe Set("Hindi")
  }

  it should "read a film's people, runtime and genre, and drop a placeholder genre and a zero runtime" in {
    film(whole, "Ebenezer").director shouldBe Seq("Ti West")
    film(whole, "Ebenezer").movie.runtimeMinutes shouldBe Some(116)
    def ebenezer(change: JsObject => JsObject) = film(read(filmsAnswer = edited(films, "Id", ebenezerId)(change)), "Ebenezer")
    ebenezer(_ + ("Duration" -> JsNumber(0))).movie.runtimeMinutes shouldBe None
    ebenezer(_ + ("Genre" -> JsString("Unknown"))).movie.genres shouldBe Nil
    ebenezer(identity).movie.genres shouldBe Seq("Fantasy")
  }

  it should "name no director for a person with no name" in {
    val nameless = edited(films, "Id", ebenezerId)(o => o + ("People" -> JsArray((o \ "People").as[Seq[JsValue]] :+ Json.obj("Role" -> "Director"))))
    film(read(filmsAnswer = nameless), "Ebenezer").director shouldBe Seq("Ti West")
  }

  it should "read a film with no title as an untitled one" in {
    film(read(filmsAnswer = edited(films, "Id", ebenezerId)(_ - "Title")), "").showtimes should not be empty
  }
}
