package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.jsoup.Jsoup
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.WireMutations.{mutations, reading}

import java.nio.file.{Files, Paths}
import java.time.LocalDate
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The DTO rewrite of the Peckhamplex, Scott, WTW and Jacro readers reads every recorded body, and every one-value mutation of its JSON, as the hand lookups did. Delete with the frozen copies once landed. */
class UkWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private def read(path: String) = Files.readString(Paths.get("test/resources/fixtures", path))
  private def bodies(path: String): Seq[String] = {
    val text = read(path)
    val all  = mutations(Json.parse(text)).toVector
    val step = math.max(1, all.size / 600)
    Seq(text) ++ all.zipWithIndex.collect { case (js, i) if i % step == 0 => Json.stringify(js) } ++ Seq("", "[]", "{}", "3", "\"x\"", "not json")
  }

  "PeckhamplexParser.films" should "read as the hand lookups did" in {
    val home   = read("peckhamplex/www.peckhamplex.london.html")
    val cards  = PeckhamplexParser.cards(home, "https://www.peckhamplex.london")
    val frozen = cards.map(c => PeckhamplexParserFrozen.Card(c.title, c.certificate, c.posterUrl, c.filmUrl))
    val cinema = UkRoster("Peckhamplex")
    val today  = LocalDate.of(2026, 12, 4)
    val v = Equivalence.assertEquivalent(bodies("peckhamplex/www.peckhamplex.london/api/v1/film/by/dates.json"),
      (b: String) => Seq(reading("films")(PeckhamplexParserFrozen.films(b, frozen, cinema, today))),
      (b: String) => Seq(reading("films")(PeckhamplexParser.films(b, cards, cinema, today))), minimum = 50, show = _.take(80))
    info(s"peckhamplex: ${v.compared} bodies compared, ${v.distinct} distinct readings")
  }

  "WtwCinemasParser.films" should "read as the hand lookups did" in {
    val cinema = UkRoster("WTWRegalWadebridge")
    val v = Equivalence.assertEquivalent(bodies("wtw-cinemas/wtwcinemas.co.uk/wadebridge/wp-admin/admin-ajax.php.b5c7c380.json"),
      (b: String) => Seq(reading("films")(WtwCinemasParserFrozen.films(b, "https://wtwcinemas.co.uk/wadebridge/", cinema, LocalDate.of(2026, 12, 3)))),
      (b: String) => Seq(reading("films")(WtwCinemasParser.films(b, "https://wtwcinemas.co.uk/wadebridge/", cinema, LocalDate.of(2026, 12, 3)))), minimum = 20, show = _.take(80))
    info(s"wtw: ${v.compared} bodies compared, ${v.distinct} distinct readings")
  }

  "JacroSiteParser.filmUrls" should "read as the hand lookups did" in {
    val home = read("jacro-sites/sandbcinemas.co.uk/minehead.html")
    val v = Equivalence.assertEquivalent(bodies("jacro-sites/sandbcinemas.co.uk/wp-admin/admin-ajax.php.b5c7c380.json") ++ bodies("jacro-sites/cinderpal.com/wp-admin/admin-ajax.php.b5c7c37e.json"),
      (b: String) => Seq(reading("filmUrls")(JacroSiteParserFrozen.filmUrls(Try(b), home))),
      (b: String) => Seq(reading("filmUrls")(JacroSiteParser.filmUrls(Try(b), home))), minimum = 50, show = _.take(80))
    info(s"jacro: ${v.compared} bodies compared, ${v.distinct} distinct readings")
  }

  "ScottCinemasParser.films" should "read as the hand lookups did, every data-tip mutated" in {
    val html = read("scott-cinemas/exmouth.scottcinemas.co.uk/nowshowing.html")
    val tips = Jsoup.parse(html).select(".time[data-tip]").asScala.map(_.attr("data-tip")).distinct.take(4).toSeq
    val pages = html +: tips.flatMap { tip =>
      val all  = (mutations(Json.parse(tip)).map(Json.stringify) ++ Iterator("not json", "[]", "")).toVector
      val step = math.max(1, all.size / 40)
      all.zipWithIndex.collect { case (m, i) if i % step == 0 =>
        val page = Jsoup.parse(html, "https://exmouth.scottcinemas.co.uk")
        page.select(".time[data-tip]").asScala.filter(_.attr("data-tip") == tip).foreach(_.attr("data-tip", m))
        page.outerHtml
      }
    }
    val cinema = UkRoster("SavoyScottCinemasExmouth")
    val today  = LocalDate.of(2026, 12, 12)
    val v = Equivalence.assertEquivalent(pages,
      (b: String) => Seq(reading("films")(ScottCinemasParserFrozen.films(b, "https://exmouth.scottcinemas.co.uk", cinema, today))),
      (b: String) => Seq(reading("films")(ScottCinemasParser.films(b, "https://exmouth.scottcinemas.co.uk", cinema, today))), minimum = 50, show = _.take(80))
    info(s"scott: ${v.compared} pages compared, ${v.distinct} distinct readings")
  }
}
