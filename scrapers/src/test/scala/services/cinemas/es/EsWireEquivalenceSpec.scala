package services.cinemas.es

import _root_.tools.Equivalence
import models.{Cinema, KinoDiana}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.WireMutations.{corpusOfBodies, files, reading}

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrites of [[TaquillaParser]], [[OcineParser]] and [[ArtesieteParser]] read every recorded body, and every one-value mutation of it, as the hand lookups did. Delete with its frozen copies once landed. */
class EsWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val cinema: Cinema = KinoDiana
  private val extra = Seq("[]", "{}", "null", "[1]", "\"x\"", "not json", "")
  private val fixtures = Paths.get("test/resources/fixtures")

  private def read(dir: String) = files(fixtures.resolve(dir)).map(Files.readString(_))

  "TaquillaParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    // A big day keeps six events and six catalogue rows, so a mutation's body fits the heap; the whole body is read unmutated too.
    def cut(text: String): String = Json.parse(text) match {
      case body: JsObject if text.length > 30000 =>
        Json.stringify(body ++ Json.obj("objects" -> (body \ "objects").asOpt[Seq[JsValue]].map(JsArray(_)).fold[JsValue](JsNull)(a => JsArray(a.value.take(6))),
          "entity_map" -> JsObject((body \ "entity_map").asOpt[JsObject].map(_.fields.take(6)).getOrElse(Nil))))
      case _ => text
    }
    val whole  = read("taquilla")
    val bodies = corpusOfBodies(whole.map(cut)) ++ whole ++ extra ++ Seq("""{"objects":{"2026-12-15":0,"2026-12-16":3,"2026-12-17":"x"}}""", """{"objects":[]}""")
    def readings(days: String => Option[Seq[LocalDate]], day: (String, Cinema) => Seq[models.CinemaMovie])(body: String) =
      Seq(reading("days")(days(body)), reading("day")(day(body, cinema)))
    val verdict = Equivalence.assertEquivalent(bodies, readings(TaquillaParserFrozen.days, TaquillaParserFrozen.day), readings(TaquillaParser.days, TaquillaParser.day), minimum = 50, show = _.take(120))
    info(s"taquilla: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "OcineParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    val bodies = corpusOfBodies(read("ocine") ++ read("ocine-html-shell")) ++ extra
    def readings(ids: String => Option[Seq[String]], film: (JsObject, String, Cinema, LocalDate) => Option[models.CinemaMovie])(body: String) =
      Seq(reading("ids")(ids(body)), reading("film")(film(Json.parse(body).as[JsObject], "https://t.example", cinema, LocalDate.of(2027, 6, 1))),
        reading("film early")(film(Json.parse(body).as[JsObject], "https://t.example", cinema, LocalDate.of(2026, 1, 1))))
    val verdict = Equivalence.assertEquivalent(bodies, readings(OcineParserFrozen.filmIds, OcineParserFrozen.film), readings(OcineParser.filmIds, OcineParser.film), minimum = 50, show = _.take(120))
    info(s"ocine: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "ArtesieteParser" should "read as the hand lookups did, whatever one value of a recorded page's sessions holds" in {
    def page(json: String) = s":fullsessionsinfo='${json.replace("&", "&amp;").replace("'", "&#39;")}'"
    val pages  = read("artesiete")
    val prop   = pages.flatMap(p => ArtesieteParser.sessionsJson(p))
    val cut    = prop.map(json => Json.stringify(JsArray(Json.parse(json).as[Seq[JsValue]].take(25))))
    val bodies = corpusOfBodies(cut).map(page) ++ pages ++ (prop ++ extra).map(page) ++ Seq("no sessions here")
    def readings(films: (String, String, Cinema) => Seq[models.CinemaMovie])(body: String) = Seq(reading("films")(films(body, "https://a.example", cinema)))
    val verdict = Equivalence.assertEquivalent(bodies, readings(ArtesieteParserFrozen.films), readings(ArtesieteParser.films), minimum = 50, show = _.take(120))
    info(s"artesiete: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
