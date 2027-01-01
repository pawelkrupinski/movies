package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.GatsbyBoxOfficeWire.{CatalogueNode, DetailsNode, Session}

/** The Gatsby box-office wire DTOs: the recorded answers decode, an absent or oddly typed field still decodes. */
class GatsbyBoxOfficeWireSpec extends AnyFlatSpec with Matchers {

  private def fixture(path: String) = FixtureFile.read(s"test/resources/fixtures/$path")
  private val Api = "api/gatsby-source-boxofficeapi"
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

  "the parser" should "book through the default provider, whatever its place, and through a relay only as a fallback" in {
    def session(providers: GatsbyBoxOfficeWire.Provider*) = Session(false, None, Nil, None, providers)
    val relay   = GatsbyBoxOfficeWire.Provider(Some("relay"), Seq("https://relay.example/x?code=2D; SSR"))
    val default = GatsbyBoxOfficeWire.Provider(Some("default"), Seq("https://purchase.example/launch/1"))
    WebediaBoxOffice.bookingUrl(session(relay, default)) shouldBe Some("https://purchase.example/launch/1")
    WebediaBoxOffice.bookingUrl(session(relay)) shouldBe Some("https://relay.example/x?code=2D")
    WebediaBoxOffice.bookingUrl(session()) shouldBe None
  }

  it should "read no running time from a zero, and whole minutes from seconds" in {
    val details = GatsbyBoxOfficeParser.parseDetails("""[{"id":"1","runtime":0},{"id":"2","runtime":5400}]""")
    details(SiteFilmId("1")).runtimeMinutes shouldBe None
    details(SiteFilmId("2")).runtimeMinutes shouldBe Some(90)
  }

  it should "name the start of an answer with no film list, at most 200 characters of it" in {
    val answer = """{"errors":[{"message":"x"}],"padding":"""" + "p" * 300 + """"}"""
    val thrown = the[IllegalStateException] thrownBy GatsbyBoxOfficeParser.parseCatalogue(answer)
    thrown.getMessage shouldBe s"the catalogue answer has no data.allMovie.nodes: ${answer.take(200)}"
  }
}
