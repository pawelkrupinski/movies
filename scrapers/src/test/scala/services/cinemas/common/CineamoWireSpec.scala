package services.cinemas.common

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.CineamoClient.{WireContent, WireShowing, given}
import tools.Equivalence

/** Cineamo's `/showings` wire DTOs: a recorded page decodes, an absent or oddly typed field still decodes, the DTO ->
 *  domain mapping stands alone, and the DTO reader reads every recorded page as the hand-lookup reader it replaced. */
class CineamoWireSpec extends AnyFlatSpec with Matchers {

  private val Dirs = Seq("test/resources/fixtures/cineamo/api.cineamo.com", "test/resources/fixtures/second-feed-facts/api.cineamo.com")
  private lazy val pages: Seq[String] =
    Dirs.flatMap(dir => Files.list(Path.of(dir)).iterator.asScala.toSeq.sorted).map(path => FixtureFile.read(path.toString))

  private def render(page: => CineamoClient.Page): Seq[String] =
    scala.util.Try(page).fold(e => Seq(s"threw ${e.getClass.getSimpleName}"), p => s"pages ${p.pageCount}" +: p.showings.map(_.toString))

  "the wire DTOs" should "decode a showing carrying only a name and a start" in {
    val wire = Json.obj("name" -> "Heat", "startDatetime" -> "2026-10-12T17:00:00Z").as[WireShowing]
    (wire.name, wire.flags, wire.content, wire.onlineTicketUrl) shouldBe ((Some("Heat"), Set.empty[String], None, None))
  }

  it should "read a field of another type as absent, and only the true flags as flags" in {
    val wire = Json.obj("name" -> 7, "state" -> 3, "isImax" -> true, "is4DX" -> false, "isScreenX" -> "yes",
      "_embedded" -> Json.obj("content" -> "none")).as[WireShowing]
    (wire.name, wire.state, wire.flags, wire.content.flatMap(_.name)) shouldBe ((None, None, Set("isImax"), None))
  }

  "toShowing" should "map a DTO to a showing with no JSON in sight" in {
    val wire = WireShowing(Some("ATMOS: Michael"), Some("scheduled"), Some("2026-10-12T17:00:00Z"), Some("567m"),
      Some("https://tickets"), None, None, Set("isDolbyAtmos"),
      Some(WireContent(Some("Michael"), Some(120), Some("2026-10-01"), None, None, Some("12"))))
    val showing = CineamoClient.toShowing(wire).get
    showing.title shouldBe "Michael"
    showing.runtimeMinutes shouldBe Some(120)
    showing.dateTime.toString shouldBe "2026-10-12T19:00"
    showing.format should contain("ATMOS")
    showing.bookingUrl shouldBe Some("https://tickets")
  }

  it should "drop a showing that is not scheduled" in {
    CineamoClient.toShowing(WireShowing(Some("Heat"), Some("cancelled"), Some("2026-10-12T17:00:00Z"), None, None, None, None, Set.empty, None)) shouldBe None
  }

  "the DTO reader" should "read every recorded page, and each page with a field removed or mistyped, as the hand-lookup reader did" in {
    val keys     = Seq("name", "state", "startDatetime", "cineamoMovieId", "onlineTicketUrl", "subtitledLanguage", "originalLanguage",
      "isSubtitled", "isOriginalLanguage", "isImax", "_embedded", "_page_count")
    val oddities = Seq(JsNull, JsNumber(7), JsString(""), JsString("eng"), JsBoolean(true), Json.arr(), Json.obj())
    val firstPage = Json.parse(pages.find(_.contains("\"showings\"")).get).as[JsObject]
    def alter(key: String, odd: Option[JsValue]): String = {
      val showings = (firstPage \ "_embedded" \ "showings").as[Seq[JsObject]].map(s => odd.fold(s - key)(v => s + (key -> v)))
      (odd.fold(firstPage - key)(v => if (key == "_page_count") firstPage + (key -> v) else firstPage) ++
        Json.obj("_embedded" -> Json.obj("showings" -> showings))).toString
    }
    val variants = pages ++ keys.flatMap(key => (None +: oddities.map(Some(_))).map(alter(key, _)))
    val verdict = Equivalence.assertEquivalent[String](variants, body => render(current(FrozenCineamoClient.parsePage(body))),
      body => render(CineamoClient.parsePage(body)), minimum = 50, show = _.take(80))
    verdict.mismatched shouldBe 0
  }

  private def current(page: FrozenCineamoClient.Page): CineamoClient.Page = CineamoClient.Page(page.showings.map(s => CineamoClient.Showing(
    s.title, s.originalTitle, s.catalogueId, s.runtimeMinutes, s.premiere, s.trailerUrl, s.posterUrl, s.ageRating,
    s.dateTime, s.bookingUrl, s.format)), page.pageCount)
}
