package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}
import services.cinemas.WireMutations.{corpusOf, files, mutations, reading}

import java.nio.file.Paths
import java.time.LocalDate

/** The DTO rewrites of the UK parsers read every recorded body, and every one-value mutation of it, as the hand lookups did. Delete with the frozen copies once landed. */
class UkWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val extra = Seq("[]", "{}", "null", "[1]", """{"records":{}}""", """{"records":[1]}""", """{"records":[]}""", "")

  private def corpus(dir: String) = corpusOf(files(Paths.get(dir))) ++ extra

  "CapitolHorshamParser.screeningLinks" should "read as the hand lookups did" in {
    val verdict = Equivalence.assertEquivalent(corpus("test/resources/fixtures/capitol"),
      (b: String) => Seq(reading("links")(CapitolHorshamParserFrozen.screeningLinks(b))),
      (b: String) => Seq(reading("links")(CapitolHorshamParser.screeningLinks(b))), minimum = 50, show = _.take(120))
    info(s"capitol: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "Stellar3CinemaParser.films" should "read as the hand lookups did" in {
    val cinema = UkRoster("BeauSejourLeisureCentreGuernsey")
    val today  = LocalDate.of(2026, 12, 7)
    val verdict = Equivalence.assertEquivalent(corpus("test/resources/fixtures/stellar3-beau-sejour"),
      (b: String) => Seq("1", "2", "3", "").map(s => reading(s"screen $s")(Stellar3CinemaParserFrozen.films(b, s, cinema, today))),
      (b: String) => Seq("1", "2", "3", "").map(s => reading(s"screen $s")(Stellar3CinemaParser.films(b, s, cinema, today))), minimum = 50, show = _.take(120))
    info(s"stellar3: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "VistaAuthHarvester.jwtExpiryMillis" should "read as the hand lookups did" in {
    def jwt(payload: JsValue) = "h." + java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(Json.stringify(payload).getBytes("UTF-8")) + ".s"
    val tokens = mutations(Json.obj("exp" -> 1767225600L, "iat" -> 1767200000L, "sub" -> "x")).map(jwt).toSeq ++ Seq("", "a", "a.b", "a.!!.c", "a." + java.util.Base64.getUrlEncoder.encodeToString("[1]".getBytes("UTF-8")) + ".c")
    val verdict = Equivalence.assertEquivalent(tokens,
      (t: String) => Seq(reading("exp")(VistaAuthHarvesterFrozen.jwtExpiryMillis(t))),
      (t: String) => Seq(reading("exp")(VistaAuthHarvester.jwtExpiryMillis(t))), minimum = 20)
    info(s"jwt: ${verdict.compared} tokens compared, ${verdict.distinct} distinct readings")
  }

  "VistaAuthHarvester.meteredBrowserHtml" should "read as the hand lookups did" in {
    val bodies = mutations(Json.obj("url" -> "https://x", "browserHtml" -> "<html>", "statusCode" -> 200)).map(Json.stringify).toSeq ++ Seq("[]", "null", "{", "")
    val verdict = Equivalence.assertEquivalent(bodies,
      (b: String) => Seq(reading("html")(scala.util.Try(VistaAuthHarvesterFrozen.browserHtml(b)).toOption.flatten)),
      (b: String) => Seq(reading("html")(VistaAuthHarvester.meteredBrowserHtml(tools.HttpOutcomeRecorder.noop)((200, b)))), minimum = 20)
    info(s"zyte: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
