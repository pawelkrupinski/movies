package services.cinemas.us

import _root_.tools.Equivalence
import models.{Cinema, KinoDiana}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.WireMutations.{corpusOf, corpusOfBodies, files, reading}

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrites of [[AmcParser]], [[RegalParser]] and [[AlamoDrafthouseParser]] read every recorded body, and every one-value mutation of it, as the hand lookups did. Delete with its frozen copies once landed. */
class UsWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val cinema: Cinema = KinoDiana
  private val extra = Seq("[]", "{}", "null", "[1]", "\"x\"", "not json", "")

  "AmcParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    val bodies = corpusOf(files(Paths.get("test/resources/fixtures/amc/graph.amctheatres.com"))) ++ extra ++ Seq("""{"data":{"viewer":{"user":{"movies":{"items":[]}}}}}""")
    def readings(day: (String, Cinema) => Seq[models.CinemaMovie])(body: String) = Seq(reading("day")(day(body, cinema)))
    val verdict = Equivalence.assertEquivalent(bodies, readings(AmcParserFrozen.parseDay), readings(AmcParser.parseDay), minimum = 50, show = _.take(120))
    info(s"amc: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "RegalParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    val dir = Paths.get("test/resources/fixtures/regal/www.regmovies.com/api")
    val whole  = Files.readString(dir.resolve("getShowtimes-batch-2026-09-12.json"))
    // The batch holds 400 theatres: keep three (so a mutation's body fits the heap) and the whole body unmutated.
    val three  = Json.stringify(Json.parse(whole).as[JsObject] ++ Json.obj("shows" -> (Json.parse(whole) \ "shows").as[Seq[JsObject]].filter(s => Set("1438", "1025", "0252").contains((s \ "TheatreCode").as[String]))))
    val bodies = corpusOf(files(dir, !_.getFileName.toString.contains("batch"))) ++ (corpusOfBodies(Seq(three)) :+ whole) ++ extra ++ Seq("""{"shows":[]}""", """{"datesWithShows":[]}""", """[{"Duration":90,"Title":"x"}]""")
    def readings(
      dates: String => Seq[LocalDate], day: (String, String, Cinema) => Seq[models.CinemaMovie], detail: String => services.cinemas.common.FilmDetail
    )(body: String) =
      Seq(reading("dates")(dates(body))) ++ Seq("1438", "1025", "0252").map(code => reading(s"day $code")(day(body, code, cinema))) :+ reading("detail")(detail(body))
    val verdict = Equivalence.assertEquivalent(bodies, readings(RegalParserFrozen.parseDates, RegalParserFrozen.parseDay, RegalParserFrozen.parseDetail),
      readings(RegalParser.parseDates, RegalParser.parseDay, RegalParser.parseDetail), minimum = 50, show = _.take(120))
    info(s"regal: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "AlamoDrafthouseParser" should "read as the hand lookups did, whatever one value of a recorded body holds" in {
    val dir = Paths.get("test/resources/fixtures/alamo-drafthouse/drafthouse.com/s/mother/v2/schedule")
    val venuePath = dir.resolve("venue/lakeline")
    val venue  = Json.parse(Files.readString(venuePath)).as[JsObject]
    val data   = (venue \ "data").as[JsObject]
    // The venue holds hundreds of sessions: keep 40 sessions and 25 presentations (so a mutation's body fits the heap) and the whole body unmutated.
    val cut    = Json.stringify(venue ++ Json.obj("data" -> (data ++ Json.obj("sessions" -> (data \ "sessions").as[Seq[JsValue]].take(40), "presentations" -> (data \ "presentations").as[Seq[JsValue]].take(25)))))
    val bodies = corpusOf(files(dir, _ != venuePath)) ++ corpusOfBodies(Seq(cut)) ++ Seq(Files.readString(venuePath)) ++ extra ++ Seq("""{"data":{}}""")
    val today = LocalDate.of(2026, 10, 1)
    def readings(
      parse: (String, AlamoVenueSlug, Cinema, LocalDate) => Seq[models.CinemaMovie], detail: (String, LocalDate) => services.cinemas.common.FilmDetail
    )(body: String) =
      Seq("lakeline", "other").flatMap(slug => Seq(LocalDate.of(2026, 10, 1), LocalDate.of(2030, 1, 1)).map(after => reading(s"parse $slug $after")(parse(body, AlamoVenueSlug(slug), cinema, after)))) :+
        reading("detail")(detail(body, today))
    val verdict = Equivalence.assertEquivalent(bodies, readings(AlamoDrafthouseParserFrozen.parse, AlamoDrafthouseParserFrozen.parseDetail),
      readings(AlamoDrafthouseParser.parse, AlamoDrafthouseParser.parseDetail), minimum = 50, show = _.take(120))
    info(s"alamo: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
