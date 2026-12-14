package services.cinemas.common

import clients.tools.FixtureFile
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.VueFilmWire.{VueFilm, VueSession, VueShowingGroup, given}

/** The Vue platform wire DTOs: the recorded films payload decodes, an absent or oddly-typed field still decodes, the
 *  DTO -> domain mapping stands alone. */
class VueCinemasPlatformWireSpec extends AnyFlatSpec with Matchers {

  private val Cinema  = UkRoster("VueCinemasIslington")
  private val Base    = VueCinemasPlatformClient.MyVueBaseUrl
  private val Fixture = FixtureFile.read("test/resources/fixtures/vue/www.myvue.com/api/microservice/showings/cinemas/10032/films.json")
  private val Films   = (Json.parse(Fixture) \ "result").as[Seq[JsObject]]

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
}
