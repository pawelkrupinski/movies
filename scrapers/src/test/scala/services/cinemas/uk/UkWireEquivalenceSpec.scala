package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.WireMutations.mutations
import scala.util.Try

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrites read every recorded body, and every sampled one-value mutation of it, as the hand lookups did. Delete with the frozen copies once landed. */
class UkWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val fixtures = "test/resources/fixtures/"
  /** What a reader gives or that it threw (the wire rewrite fails on the same inputs, not always with the same exception class). */
  private def reading(name: String)(f: => Any): String = s"$name ${Try(f).fold(_ => "threw", _.toString)}"
  private def read(path: String) = Files.readString(Paths.get(fixtures + path))

  /** The recorded body and a sample of at most ~400 of its one-value mutations. */
  private def corpus(body: String, sampled: Int = 400): Seq[String] = {
    val parsed = Json.parse(body)
    val stride = math.max(1, mutations(parsed).size / sampled)
    body +: mutations(parsed).zipWithIndex.collect { case (js, i) if i % stride == 0 => Json.stringify(js) }.toVector
  }

  private val Extra = Seq("", "{}", "[]", "null", "[1,\"a\",null,[]]", """{"films":[1],"screenings":[2],"resources":{}}""", """{"films":{"a":1},"screenings":{"b":"x"},"screeningTypes":[1]}""")

  "ElectricCinemaParser.films" should "read the recorded data file and its mutations as the hand lookups did" in {
    val body = read("electric/www.electriccinema.co.uk/data/data.json")
    for (id <- Seq("603", "602")) {
      val verdict = Equivalence.assertEquivalent(corpus(body) ++ Extra,
        (b: String) => Seq(reading("films")(ElectricCinemaParserFrozen.films(b, ElectricCinemaId(id), "https://x", UkRoster("ElectricCinemaLondon"), LocalDate.of(2026, 12, 4)))),
        (b: String) => Seq(reading("films")(ElectricCinemaParser.films(b, ElectricCinemaId(id), "https://x", UkRoster("ElectricCinemaLondon"), LocalDate.of(2026, 12, 4)))),
        minimum = 50, show = _.take(80))
      info(s"electric $id: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
    }
  }

  "KinoDigitalParser" should "read the recorded answers and their mutations as the hand lookups did" in {
    val today = LocalDate.of(2026, 12, 4)
    val cinema = UkRoster("KinoRye")
    for (town <- Seq("rye", "hawkhurst")) {
      val dir      = s"kino-digital/www.kinodigital.co.uk/api/kino/$town/"
      val films    = read(dir + "films.json")
      val sessions = read(dir + "sessions.json")
      val inputs = corpus(films).map(_ -> sessions) ++ corpus(sessions).map(films -> _) ++ Extra.flatMap(e => Seq(e -> sessions, films -> e, e -> e))
      val verdict = Equivalence.assertEquivalent(inputs,
        (in: (String, String)) => Seq(reading("films")(KinoDigitalParserFrozen.films(in._1, in._2, "tok", cinema, today))),
        (in: (String, String)) => Seq(reading("films")(KinoDigitalParser.films(in._1, in._2, "tok", cinema, today))), minimum = 50, show = _.toString.take(80))
      info(s"kino $town: ${verdict.compared} pairs compared, ${verdict.distinct} distinct readings")
    }
    val config = read("kino-digital/www.kinodigital.co.uk/api/cms/config.json")
    val verdict = Equivalence.assertEquivalent((corpus(config) ++ Extra).flatMap(b => Seq("rye", "hawkhurst", "nowhere").map(b -> _)),
      (in: (String, String)) => Seq(reading("token")(KinoDigitalParserFrozen.siteToken(in._1, in._2))),
      (in: (String, String)) => Seq(reading("token")(KinoDigitalParser.siteToken(in._1, in._2))), minimum = 20, show = _.toString.take(80))
    info(s"kino config: ${verdict.compared} compared, ${verdict.distinct} distinct readings")
  }

  "SaffronScreenParser" should "read the recorded pages and their mutations as the hand lookups did" in {
    val today      = LocalDate.of(2026, 12, 4)
    val cinema     = UkRoster("SaffronScreen")
    val dir        = "saffron/saffronscreen.com/wp-json/wp/v2/"
    val screenings = read(dir + "screening/page-1.json")
    val films      = read(dir + "film/page-1.json")
    val pairs      = corpus(screenings).map(_ -> films) ++ corpus(films).map(screenings -> _) ++ Extra.flatMap(e => Seq(e -> films, screenings -> e, e -> e))
    val verdict = Equivalence.assertEquivalent(pairs,
      (in: (String, String)) => Seq(reading("films")(SaffronScreenParserFrozen.films(SaffronScreenParserFrozen.items(in._1), SaffronScreenParserFrozen.items(in._2), cinema, today))),
      (in: (String, String)) => Seq(reading("films")(SaffronScreenParser.films(SaffronScreenParser.screeningPage(in._1), SaffronScreenParser.filmPage(in._2), cinema, today))),
      minimum = 50, show = _.toString.take(80))
    info(s"saffron: ${verdict.compared} pairs compared, ${verdict.distinct} distinct readings")
  }

  "IndyShowingsParser" should "read the recorded answers and their mutations as the hand lookups did" in {
    val today  = LocalDate.of(2026, 12, 4)
    val cinema = UkRoster("GrosvenorCinemaGlasgow")
    val dir    = "indy/api-uk.indy.systems/"
    for (venue <- Seq("winter-garden-rothesay", "regent-street-london", "jam-jar-whitley-bay", "grosvenor-glasgow")) {
      val showings = read(dir + venue + ".showings.json")
      val inputs   = corpus(showings, 60) ++ Extra ++ Seq("""{"errors":null}""", """{"data":null}""", """{"data":{"d0":{"data":[{"published":true,"time":"2026-12-04T19:00:00Z"}]}}}""",
        """{"data":{"d0":{"data":[{"published":true,"time":"2026-12-04T19:00:00Z","movie":{"id":"a"}},{"published":true,"time":"2026-12-04T20:00:00Z","movie":null}]}}}""")
      val verdict = Equivalence.assertEquivalent(inputs,
        (b: String) => Seq(reading("films")(IndyShowingsParserFrozen.films(b, "https://x", cinema, today))),
        (b: String) => Seq(reading("films")(IndyShowingsParser.films(b, "https://x", cinema, today))), minimum = 20, show = _.take(80))
      info(s"indy $venue: ${verdict.compared} answers compared, ${verdict.distinct} distinct readings")
      val days = read(dir + venue + ".days.json")
      val dayVerdict = Equivalence.assertEquivalent(corpus(days) ++ Extra,
        (b: String) => Seq(reading("days")(IndyShowingsParserFrozen.days(b))), (b: String) => Seq(reading("days")(IndyShowingsParser.days(b))), minimum = 20, show = _.take(80))
      info(s"indy $venue days: ${dayVerdict.compared} compared, ${dayVerdict.distinct} distinct readings")
    }
  }
}
