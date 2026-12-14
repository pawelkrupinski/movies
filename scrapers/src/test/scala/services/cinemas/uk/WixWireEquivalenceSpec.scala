package services.cinemas.uk

import _root_.tools.Equivalence
import models.{TimeZones, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.WireMutations.{mutations, reading}
import services.cinemas.common.{WixEventsClient, WixEventsClientFrozen}

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrite of the Wix Events readers reads every recorded page, and every one-value mutation of its warmup data, as the hand lookups did. Delete with the frozen copies once landed. */
class WixWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Block = """(?s)(<script[^>]*id="wix-warmup-data"[^>]*>)(.*?)(</script>)""".r
  private val cinema = UkRoster("TheNewVicTisburyVillageHall")
  private val today  = LocalDate.of(2026, 12, 6)

  /** The page itself and its warmup data with one value replaced, at most `Sampled` of them, evenly spaced. */
  private def pages(path: String): Seq[String] = {
    val html = Files.readString(Paths.get("test/resources/fixtures", path))
    Block.findFirstMatchIn(html).fold(Seq(html)) { m =>
      val all    = mutations(Json.parse(m.group(2))).toVector
      val stride = math.max(1, all.size / 400)
      html +: all.zipWithIndex.collect { case (js, i) if i % stride == 0 =>
        html.substring(0, m.start(2)) + Json.stringify(js).replace("$", "\\$") + html.substring(m.end(2))
      }
    }
  }

  private val Extra = Seq("", "<html></html>", """<script type="application/json" id="wix-warmup-data">{}</script>""", """<script type="application/json" id="wix-warmup-data">{"events":[]}</script>""")

  "WixEventsClient.parse" should "read as the hand lookups did" in {
    val verdict = Equivalence.assertEquivalent(pages("steinhaus-bautzen/www.steinhaus-bautzen.de/kino.html") ++ Extra,
      (b: String) => Seq(reading("parse")(WixEventsClientFrozen.parse(b, "02625", TimeZones.Germany, cinema))),
      (b: String) => Seq(reading("parse")(WixEventsClient.parse(b, "02625", TimeZones.Germany, cinema))), minimum = 50, show = _.take(80))
    info(s"steinhaus: ${verdict.compared} pages compared, ${verdict.distinct} distinct readings")
  }

  "WixEventsCinemaParser.films" should "read as the hand lookups did, in both programmes" in {
    val sandwich = pages("wixcinema/www.empiresandwich.co.uk/.html") ++ Extra
    val newVic   = pages("wixcinema/www.newvictisbury.com/events.html") ++ Extra
    val v1 = Equivalence.assertEquivalent(sandwich,
      (b: String) => Seq(reading("films")(WixEventsCinemaParserFrozen.films(b, "https://www.empiresandwich.co.uk", cinema, today))),
      (b: String) => Seq(reading("films")(WixEventsCinemaParser.films(b, "https://www.empiresandwich.co.uk", cinema, today))), minimum = 50, show = _.take(80))
    val v2 = Equivalence.assertEquivalent(newVic,
      (b: String) => Seq(reading("films")(WixEventsCinemaParserFrozen.films(b, "https://www.newvictisbury.com", cinema, today, WixEventsCinemaParserFrozen.Programme.Mixed))),
      (b: String) => Seq(reading("films")(WixEventsCinemaParser.films(b, "https://www.newvictisbury.com", cinema, today, WixEventsCinemaParser.Programme.Mixed))), minimum = 50, show = _.take(80))
    info(s"sandwich: ${v1.compared} pages compared, ${v1.distinct} distinct; new vic: ${v2.compared} compared, ${v2.distinct} distinct")
  }

  "ChiddingfoldCinemaParser.film" should "read as the hand lookups did" in {
    val origin = "https://www.chiddingfoldcinema.com"
    val home   = Files.readString(Paths.get("test/resources/fixtures/wixcinema/www.chiddingfoldcinema.com/.html"))
    val card   = ChiddingfoldCinemaParser.cards(home, origin).head
    val frozen = ChiddingfoldCinemaParserFrozen.Card(card.title, card.eventUrl, card.genres, card.certificate, card.runtimeMinutes, card.synopsis)
    val events = pages("wixcinema/www.chiddingfoldcinema.com/events/pressure.html") ++ pages("wixcinema/www.chiddingfoldcinema.com/events/truth-treason.html") ++ Extra
    val verdict = Equivalence.assertEquivalent(events,
      (b: String) => Seq(reading("film")(ChiddingfoldCinemaParserFrozen.film(frozen, b, cinema, LocalDate.of(2026, 12, 1)))),
      (b: String) => Seq(reading("film")(ChiddingfoldCinemaParser.film(card, b, cinema, LocalDate.of(2026, 12, 1)))), minimum = 50, show = _.take(80))
    info(s"chiddingfold: ${verdict.compared} pages compared, ${verdict.distinct} distinct readings")
  }
}
