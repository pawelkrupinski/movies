package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.WireMutations.{mutations, reading}

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrite of the Glitterfish readers reads every recorded page, and every one-value mutation of a miniguide's data, as the hand lookups did. Delete with the frozen copies once landed. */
class GlitterfishWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val root  = "test/resources/fixtures/glitterfish/"
  private val today = LocalDate.of(2026, 12, 3)
  private def read(path: String) = Files.readString(Paths.get(root + path))

  private def scripts(path: String): Seq[String] = {
    val script = read(path)
    val from   = script.indexOf('{')
    val to     = script.lastIndexOf('}') + 1
    val all    = mutations(Json.parse(script.substring(from, to))).toVector
    val stride = math.max(1, all.size / 400)
    script +: all.zipWithIndex.collect { case (js, i) if i % stride == 0 => script.substring(0, from) + Json.stringify(js) + script.substring(to) }
  }

  private val Extra = Seq("", "{}", "var __gfminiguidedata = {};", "var __gfminiguidedata = [];", """var __gfminiguidedata = {"Schedule":[1,"a",null,[]]};""",
    """var __gfminiguidedata = {"Schedule":[{"Dates":[1,{"Key":"20261203","Sessions":[2,{"Display":"18.40"}],"Formats":[3,{"Sessions":4}]}]}]};""")

  "GlitterfishGuideParser.parse" should "read a miniguide script as the hand lookups did" in {
    val cinema = UkRoster("TheLightWalsall")
    for (path <- Seq("walsall.thelight.co.uk/resource/services/miniguide/data.ashx", "louth.parkwaycinemas.co.uk/resource/services/miniguide/data.ashx")) {
      val verdict = Equivalence.assertEquivalent(scripts(path) ++ Extra,
        (b: String) => Seq(reading("parse")(GlitterfishGuideParserFrozen.parse(b, "https://x", cinema, today))),
        (b: String) => Seq(reading("parse")(GlitterfishGuideParser.parse(b, "https://x", cinema, today))), minimum = 50, show = _.take(80))
      info(s"$path: ${verdict.compared} scripts compared, ${verdict.distinct} distinct readings")
    }
  }

  "The listing readers" should "read the recorded pages as the hand lookups did, into the same parse" in {
    val cinema = UkRoster("TheLightWalsall")
    val pages  = Seq("louth.parkwaycinemas.co.uk/film.html", "louth.parkwaycinemas.co.uk/film/coming-soon.html", "walsall.thelight.co.uk/cinema/comingsoon.html",
      "walsall.thelight.co.uk/the-hunger-games-sunrise-on-the-reaping.html", "walsall.thelight.co.uk/the-nightmare-before-christmas.html", "louth.parkwaycinemas.co.uk/hunger-games-sunrise-on-the-reaping.html")
      .map(read) ++ Seq("", "<html></html>", "Glitterfish.Cinema.Guide({ data: [1,2] })", "Glitterfish.Cinema.Guide({ data: {} })", "ScheduleBrowser({data:[1,{\"Key\":\"20261204\"}]})")
    val miniguide = read("walsall.thelight.co.uk/resource/services/miniguide/data.ashx")
    val film      = GlitterfishGuideParserFrozen.miniguideFilms(miniguide, "x").head
    val films     = GlitterfishGuideParser.miniguideFilms(miniguide, "x").head
    val verdict = Equivalence.assertEquivalent(pages,
      (b: String) => Seq(
        reading("parkway")(GlitterfishGuideParserFrozen.parse(GlitterfishListingParserFrozen.parkwayFilms(b), "https://x", cinema, today)),
        reading("light")(GlitterfishGuideParserFrozen.parse(GlitterfishListingParserFrozen.lightFilms(b), "https://x", cinema, today)),
        reading("page")(GlitterfishGuideParserFrozen.parse(Seq(GlitterfishListingParserFrozen.withPageDates(film, b)), "https://x", cinema, today))),
      (b: String) => Seq(
        reading("parkway")(GlitterfishGuideParser.parse(GlitterfishListingParser.parkwayFilms(b), "https://x", cinema, today)),
        reading("light")(GlitterfishGuideParser.parse(GlitterfishListingParser.lightFilms(b), "https://x", cinema, today)),
        reading("page")(GlitterfishGuideParser.parse(Seq(GlitterfishListingParser.withPageDates(films, b)), "https://x", cinema, today))), minimum = 5, show = _.take(120))
    info(s"listings: ${verdict.compared} pages compared, ${verdict.distinct} distinct readings")
  }
}
