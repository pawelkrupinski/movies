package services.cinemas.roster

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.roster.RosterAuditFixtures.*

/** The chains' venue-list wire DTOs: each recorded list decodes, a venue with every optional field missing still decodes, a mistyped field reads as absent. */
class ChainDirectoryWireSpec extends AnyFlatSpec with Matchers {
  "ChainDirectoryWire" should "decode each chain's recorded venue list" in {
    Json.parse(page(HeliosCinemas)).as[Seq[ChainDirectoryWire.HeliosCinema]](using ChainDirectoryWire.heliosReads).flatMap(_.city) should not be empty
    Json.parse(page(CinemaCityCinemas)).as[Seq[ChainDirectoryWire.CinemaCityCinema]](using ChainDirectoryWire.cinemaCityReads).flatMap(_.address).flatMap(_.city) should not be empty
    Json.parse(page(MultikinoCinemas)).as[Seq[ChainDirectoryWire.MultikinoCinema]](using ChainDirectoryWire.multikinoReads).flatMap(_.cinemaName) should not be empty
  }

  it should "decode a venue with every optional field missing" in {
    Json.arr(Json.obj()).as[Seq[ChainDirectoryWire.HeliosCinema]](using ChainDirectoryWire.heliosReads) shouldBe Seq(ChainDirectoryWire.HeliosCinema(None, None, None, None, None))
    Json.obj("body" -> Json.obj("cinemas" -> Json.arr(Json.obj()))).as[Seq[ChainDirectoryWire.CinemaCityCinema]](using ChainDirectoryWire.cinemaCityReads) shouldBe
      Seq(ChainDirectoryWire.CinemaCityCinema(None, None, None, None))
    Json.obj("result" -> Json.arr(Json.obj())).as[Seq[ChainDirectoryWire.MultikinoCinema]](using ChainDirectoryWire.multikinoReads) shouldBe Nil
  }

  it should "read a mistyped field as absent and refuse a list of another shape" in {
    Json.arr(Json.obj("id" -> 5, "city" -> " Łódź ", "latitude" -> "north")).as[Seq[ChainDirectoryWire.HeliosCinema]](using ChainDirectoryWire.heliosReads) shouldBe
      Seq(ChainDirectoryWire.HeliosCinema(None, Some("Łódź"), None, None, None))
    Json.obj("body" -> 1).validate[Seq[ChainDirectoryWire.CinemaCityCinema]](using ChainDirectoryWire.cinemaCityReads).isError shouldBe true
  }
}
