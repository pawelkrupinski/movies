package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.uk.KinoDigitalWire.SiteTokens
import services.cinemas.uk.SchemaOrgWire.*
import tools.JsonLdNodes

/** The schema.org wire shapes of the UK venues' own sites and the Kino site tokens: recorded pages decode with their facts, an object with every field missing still decodes, a mistyped field reads as absent. */
class SchemaOrgWireSpec extends AnyFlatSpec with Matchers {

  private val cinesyncPage = FixtureFile.read("test/resources/fixtures/cinesync/www.oxfordcinema.co.uk/movies/focker-in-law-2026.html")

  "SchemaOrgWire" should "decode the recorded CINEsync film page's Movie and ScreeningEvents" in {
    val nodes   = JsonLdNodes.of(cinesyncPage)
    val movie   = nodes.ofType("Movie").head.as[MovieNode]
    movie.name.value should not be empty
    movie.duration should not be empty
    movie.genre should not be empty
    movie.actor.flatMap(_.name) should not be empty
    val screenings = nodes.ofType("ScreeningEvent").map(_.as[ScreeningNode])
    screenings should not be empty
    screenings.flatMap(_.startDate) should have size screenings.size
    screenings.flatMap(_.bookingUrl) should not be empty
  }

  it should "decode the recorded Tivoli category page's Events" in {
    val events = JsonLdNodes.of(FixtureFile.read("test/resources/fixtures/tivoli-wimborne/www.tivoliwimborne.co.uk/event-category/film-satellite/.html")).ofType("Event").map(_.as[EventNode])
    events should have size 5
    events.flatMap(_.name) should have size 5
    events.flatMap(_.startDate) should have size 5
  }

  it should "decode the recorded Holyhead film page's Movie" in {
    val movie = JsonLdNodes.of(FixtureFile.read("test/resources/fixtures/holyhead-cinema/www.holyheadcinema.co.uk/films/focker-in-law/.html")).ofType("Movie").head.as[MovieNode]
    movie.name should not be empty
    movie.duration should not be empty
    movie.imageUrl should not be empty
  }

  it should "decode an object with every field missing, and read mistyped fields as absent" in {
    Json.parse("{}").as[MovieNode] shouldBe MovieNode(None, None, None, None, None, None, None, Nil, Nil, Nil, Nil, None)
    Json.parse("{}").as[ScreeningNode] shouldBe ScreeningNode(None, None, None)
    Json.parse("{}").as[EventNode] shouldBe EventNode(None, None, None, None, None)
    val movie = Json.parse("""{"name":4,"genre":"Drama","image":["a","b"],"actor":[{"name":"X"},"Y"],"director":{"name":"Z"},"trailer":"t"}""").as[MovieNode]
    movie shouldBe MovieNode(None, None, None, None, None, None, Some(Seq("a", "b")), Nil, Nil, Seq(Named(Some("X")), Named(None)), Nil, None)
    Json.parse("""{"image":"a"}""").as[MovieNode].imageUrl shouldBe Some("a")
  }

  "KinoDigitalWire.SiteTokens" should "decode a town-to-token object in order, dropping a token that is no string" in {
    Json.parse("""{"rye":"abc","hawkhurst":"def","x":4}""").as[SiteTokens] shouldBe SiteTokens(Seq("rye" -> "abc", "hawkhurst" -> "def"))
    Json.parse("{}").as[SiteTokens] shouldBe SiteTokens(Nil)
  }

  private implicit class Opt[A](opt: Option[A]) { def value: A = opt.getOrElse(fail("expected a value")) }
}
