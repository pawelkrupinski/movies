package services.cinemas.common

import clients.tools.FixtureFile
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.VueFilmWire.{VueFilm, VueSession, VueShowingGroup, given}
import tools.Equivalence

/** The Vue platform wire DTOs: the recorded films payload decodes, an absent or oddly-typed field still decodes, the
 *  DTO -> domain mapping stands alone, and the DTO parser reads exactly what the hand-lookup parser it replaced read. */
class VueCinemasPlatformWireSpec extends AnyFlatSpec with Matchers {

  private val Cinema  = UkRoster("VueCinemasIslington")
  private val Base    = VueCinemasPlatformClient.MyVueBaseUrl
  private val Fixture = FixtureFile.read("test/resources/fixtures/vue/www.myvue.com/api/microservice/showings/cinemas/10032/films.json")
  /** The keys the parser reads, and a few small films to vary them on (the whole payload, 37 films, once). */
  private val ReadKeys = Seq("filmTitle", "runningTime", "genres", "originalTitle", "posterImageSrc", "filmUrl", "synopsisShort",
    "cast", "director", "showingGroups", "filmId", "movieXchangeCode", "trailers", "certificate")
  private val Films   = (Json.parse(Fixture) \ "result").as[Seq[JsObject]]

  private lazy val Sample = Films.filter(_.toString.length < 60000).take(3)

  "the DTOs" should "decode every film of the recorded payload" in {
    Films.flatMap(_.asOpt[VueFilm]).size shouldBe Films.size
    Films.flatMap(_.asOpt[VueFilm]).flatMap(_.showingGroups).flatMap(_.sessions) should not be empty
  }

  it should "decode a film that carries only a title" in {
    val film = Json.obj("filmTitle" -> "Solo").as[VueFilm]
    film.filmTitle shouldBe Some("Solo")
    (film.runningTime, film.genres, film.showingGroups, film.firstTrailer, film.certificate) shouldBe ((None, Nil, Nil, None, None))
  }

  it should "read a field of another type as absent" in {
    val film = Json.obj("filmTitle" -> "Odd", "runningTime" -> "long", "genres" -> 3, "showingGroups" -> Json.obj(),
      "certificate" -> "15", "trailers" -> Json.arr(7)).as[VueFilm]
    (film.runningTime, film.genres, film.showingGroups, film.certificate.flatMap(_.name), film.firstTrailer) shouldBe ((None, Nil, Nil, None, None))
  }

  "toCinemaMovie" should "map a DTO to the domain with no JSON in sight" in {
    val film = VueFilm(Some("Heat"), Some(170), Seq("Crime"), Some("Heat"), None, Some("/film/heat"), Some("<b>Cops</b>"),
      Seq("Al Pacino", "Robert De Niro"), Seq("Michael Mann"),
      Seq(VueShowingGroup(Seq(VueSession(Some("2026-08-30T11:10:00"), Some("/book/1"), Some("Screen 2"), Nil)))),
      Some("HO1"), None, None, None)
    val mapped = VueCinemasPlatformParser.toCinemaMovie(film, Cinema, "https://vue.test").get
    mapped.movie.title shouldBe "Heat"
    mapped.movie.originalTitle shouldBe None
    mapped.filmUrl shouldBe Some("https://vue.test/film/heat")
    mapped.cast shouldBe Seq("Al Pacino", "Robert De Niro")
    mapped.externalIds shouldBe Map("vue" -> "HO1")
    mapped.showtimes.map(_.bookingUrl) shouldBe Seq(Some("https://vue.test/book/1"))
  }

  it should "map an untitled DTO to nothing" in {
    VueCinemasPlatformParser.toCinemaMovie(Json.obj().as[VueFilm], Cinema, Base) shouldBe None
  }

  "the DTO parser" should "read every variant of the recorded payload as the hand-lookup parser did" in {
    val keys     = ReadKeys
    val oddities = Seq(JsNull, JsNumber(7), JsString(""), JsString("x"), Json.arr(), Json.obj(), Json.arr(JsNull, 1))
    val variants = Seq(Fixture) ++ keys.flatMap { key =>
      (None +: oddities.map(Some(_))).map(odd => alter(key, odd))
    } ++ Seq("""{"result": 3}""", """{}""", """{"result":[1,"a",null,{"filmTitle":"A","showingGroups":[1,{"sessions":[2,{"startTime":"2026-01-02T03:04:05"}]}]}]}""")
    val render = (parse: (String, models.Cinema, String) => Seq[models.CinemaMovie]) => (json: String) => {
      val result = scala.util.Try(parse(json, Cinema, Base))
      result.fold(e => Seq(s"threw ${e.getClass.getSimpleName}"), _.map(m => s"${m.movie.title} ${m.showtimes.size} #${m.toString.hashCode}"))
    }
    val verdict = Equivalence.assertEquivalent(variants, render(FrozenVueParser.parse), render(VueCinemasPlatformParser.parse),
      minimum = 50, show = _.take(80))
    verdict.mismatched shouldBe 0
  }

  /** The payload with `key` of the sample films replaced by `odd`, or removed. */
  private def alter(key: String, odd: Option[JsValue]): String = {
        Json.obj("result" -> Sample.map(film => odd.fold(film - key)(v => film + (key -> v)))).toString
  }
}
