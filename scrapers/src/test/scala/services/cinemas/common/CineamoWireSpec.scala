package services.cinemas.common

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.common.CineamoClient.{WireContent, WireShowing, WirePage, given}

/** Cineamo's `/showings` wire DTOs: a recorded page decodes, an absent or oddly typed field still decodes, and the DTO ->
 *  domain mapping stands alone. */
class CineamoWireSpec extends AnyFlatSpec with Matchers {

  private val Dirs = Seq("test/resources/fixtures/cineamo/api.cineamo.com", "test/resources/fixtures/second-feed-facts/api.cineamo.com")
  private lazy val pages: Seq[String] =
    Dirs.flatMap(dir => Files.list(Path.of(dir)).iterator.asScala.toSeq.sorted).map(path => FixtureFile.read(path.toString))

  "the wire DTOs" should "decode every recorded page with its showings" in {
    val decoded = pages.flatMap(page => Json.parse(page).asOpt[WirePage])
    decoded should not be empty
    decoded.flatMap(_.showings).flatMap(_.name) should not be empty
  }

  it should "decode a showing carrying only a name and a start" in {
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
}
