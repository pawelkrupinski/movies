package services.cinemas.common

import clients.tools.FixtureFile
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.GatsbyBoxOfficeWire.{CatalogueNode, DetailsNode, Session}
import tools.Equivalence

/** The Gatsby box-office wire DTOs: the recorded answers decode, an absent or oddly typed field still decodes, and the DTO parser
 *  reads exactly what the hand-lookup parser it replaced read, on every recorded answer and one-value variant of each. */
class GatsbyBoxOfficeWireSpec extends AnyFlatSpec with Matchers {

  private def fixture(path: String) = FixtureFile.read(s"test/resources/fixtures/$path")
  private val Api = "api/gatsby-source-boxofficeapi"
  private val Cinema = UkRoster("ShowcaseDeLuxBluewater")
  /** (schedule, its theatre, catalogue, details): each brand's recorded answers. */
  private val Brands = Seq(
    ("showcase/www.showcasecinemas.co.uk/$Api/schedule.c54d6d9a.json", "X06JR", "showcase/www.showcasecinemas.co.uk/page-data/sq/d/3836549025.json", "everyman/film-details.json"),
    ("cineworld/www.cineworld.co.uk/$Api/schedule.ec33ebc2.json", "G01HN", "cineworld/www.cineworld.co.uk/page-data/sq/d/3836549025.json", "cineworld/www.cineworld.co.uk/$Api/movies.2bbfb75b.json"),
    ("showcase-us/www.showcasecinemas.com/$Api/schedule.bfad12a2", "X0C11", "showcase-us/www.showcasecinemas.com/page-data/sq/d/3836549025.json", "showcase-us/www.showcasecinemas.com/$Api/movies.ae4b9e3c"),
    ("waterfront-greenock/www.waterfrontcinema.co.uk/$Api/schedule.44550838.json", "X077J", "waterfront-greenock/www.waterfrontcinema.co.uk/page-data/sq/d/3836549025.json", "everyman/film-details.json"),
  ).map((s, t, c, d) => (fixture(s.replace("$Api", Api)), t, fixture(c), fixture(d.replace("$Api", Api))))

  "the DTOs" should "decode the recorded answers" in {
    val (schedule, theatre, catalogue, details) = Brands.head
    GatsbyBoxOfficeWire.schedule(schedule, BoxOfficeTheaterId(theatre)) should not be empty
    GatsbyBoxOfficeWire.catalogue(catalogue).get.flatMap(_.title) should not be empty
    GatsbyBoxOfficeWire.details(details).flatMap(_.runtime) should not be empty
  }

  it should "decode a node with every field absent" in {
    GatsbyBoxOfficeWire.catalogue("""{"data":{"allMovie":{"nodes":[{}]}}}""") shouldBe Some(Seq(CatalogueNode(None, None, None, None, None, None, Nil)))
    GatsbyBoxOfficeWire.details("""[{}]""") shouldBe Seq(DetailsNode(None, Nil, Nil, Nil, None, None, None, None))
  }

  it should "read a field of another type as absent" in {
    val films = GatsbyBoxOfficeWire.schedule(
      """{"T":{"schedule":{"1":{"2026-01-01":[{"isExpired":"no","startsAt":3,"tags":"a","screen":"s","data":{"ticketing":[5,{"urls":"u"}]}}]},"2":3,"3":{"d":"x"}}}}""", BoxOfficeTheaterId("T"))
    films.map(_.filmId) shouldBe Seq(SiteFilmId("1"), SiteFilmId("2"), SiteFilmId("3"))
    films.head.dates.head._2 shouldBe Seq(Session(false, None, Nil, None, Seq(GatsbyBoxOfficeWire.Provider(None, Nil), GatsbyBoxOfficeWire.Provider(None, Nil))))
    films(1).dates shouldBe Nil
    films(2).dates shouldBe Seq("d" -> Nil)
    GatsbyBoxOfficeWire.details("""{"id":"1"}""") shouldBe Nil
    GatsbyBoxOfficeWire.details("""[{"id":"1","runtime":"long","direction":"A","casting":[1]}]""").head shouldBe
      DetailsNode(Some("1"), Nil, Nil, Nil, None, None, None, None)
  }

  "the DTO parser" should "read every variant of the recorded answers as the hand-lookup parser did" in {
    val keys = Seq("isExpired", "startsAt", "tags", "screen", "name", "data", "ticketing", "provider", "urls", "id", "title", "originalTitle",
      "poster", "path", "genres", "trailer", "youtube", "direction", "coDirection", "casting", "runtime", "synopsis", "certificate", "release",
      "schedule", "allMovie", "nodes")
    val variants = Brands.flatMap { case (schedule, theatre, catalogue, details) =>
      // a sample of the films, and the catalogue nodes of just those: the whole answers once, the variants on the sample (heap)
      val films = (Json.parse(schedule) \ theatre \ "schedule").as[JsObject].fields.take(8)
      val small = Json.obj(theatre -> Json.obj("schedule" -> JsObject(films))).toString
      val nodes = (Json.parse(catalogue) \ "data" \ "allMovie" \ "nodes").as[Seq[JsObject]].filter(n => films.exists(f => (n \ "id").asOpt[String].contains(f._1)))
      val sampleCatalogue = Json.obj("data" -> Json.obj("allMovie" -> Json.obj("nodes" -> nodes))).toString
      val sampleDetails = JsArray((Json.parse(details).asOpt[Seq[JsValue]].getOrElse(Nil)).take(6)).toString
      (schedule, theatre, catalogue, details) +: keys.flatMap(key => (None +: WireVariants.Oddities.map(Some(_))).flatMap { odd =>
        Seq((alter(small, key, odd), theatre, sampleCatalogue, sampleDetails), (small, theatre, alter(sampleCatalogue, key, odd), sampleDetails),
          (small, theatre, sampleCatalogue, alter(sampleDetails, key, odd)))
      })
    } ++ Seq(("""{"T":3}""", "T", "{}", "[]"), ("[]", "T", """{"data":{"allMovie":{"nodes":[]}}}""", "3"))
    val render = (parse: ((String, String, String, String)) => Seq[models.CinemaMovie]) => (input: (String, String, String, String)) =>
      scala.util.Try(parse(input)).fold(e => Seq(s"threw ${e.getClass.getSimpleName}"), _.map(m => s"${m.movie.title} #${m.toString.hashCode}"))
    val frozen = (in: (String, String, String, String)) => {
      val (s, t, c, d) = in
      FrozenGatsbyBoxOfficeParser.parse(s, c, FrozenGatsbyBoxOfficeParser.Venue(BoxOfficeTheaterId(t), Cinema, "https://x"), FrozenGatsbyBoxOfficeParser.parseDetails(d).map((k, v) =>
        k -> FrozenGatsbyBoxOfficeParser.FilmDetails(v.directors, v.runtimeMinutes, v.cast, v.synopsis, v.certificate, v.releaseYear)))
    }
    val current = (in: (String, String, String, String)) => {
      val (s, t, c, d) = in
      GatsbyBoxOfficeParser.parse(s, c, GatsbyBoxOfficeParser.Venue(BoxOfficeTheaterId(t), Cinema, "https://x"), GatsbyBoxOfficeParser.parseDetails(d))
    }
    val verdict = Equivalence.assertEquivalent(variants, render(frozen), render(current), minimum = 50, show = _._2)
    verdict.mismatched shouldBe 0
  }

  private def alter(body: String, key: String, odd: Option[JsValue]): String = WireVariants.alter(Json.parse(body), key, odd).toString
}
