package services.cinemas.de

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** Arsenal's calendar wire DTOs: a recorded page decodes, a screening with every optional field missing still decodes, a mistyped field reads as absent. */
class ArsenalBerlinWireSpec extends AnyFlatSpec with Matchers {
  private val Page = Json.parse(FixtureFile.read("test/resources/fixtures/arsenal-berlin/www.arsenal-berlin.de/api/v1/search/calendar/.2b88d3e4"))
  private val Documents = (Page \ "content" \ "colPos0" \ 0 \ "content" \ "data" \ "documents").as[JsObject]
  private val First = (Documents \ "list" \ "results" \ 0).as[JsObject]

  private def decoded(results: JsValue, pagination: JsValue = Json.obj("numberOfPages" -> 3)): ArsenalBerlinWire.Documents =
    Json.obj("content" -> Json.obj("colPos0" -> Json.arr(Json.obj("content" -> Json.obj("data" -> Json.obj(
      "documents" -> Json.obj("pagination" -> pagination, "list" -> Json.obj("results" -> results)))))))).as[ArsenalBerlinWire.Documents](using ArsenalBerlinWire.documentsReads)

  "ArsenalBerlinWire" should "decode the recorded calendar page with its page count and screenings" in {
    val documents = Page.as[ArsenalBerlinWire.Documents](using ArsenalBerlinWire.documentsReads)
    documents.numberOfPages should not be empty
    documents.results.flatMap(_.title) should not be empty
    documents.results.flatMap(_.dateText) should not be empty
  }

  it should "decode a screening with every optional field missing" in {
    decoded(Json.arr(Json.obj("title" -> "Solo"))).results shouldBe Seq(ArsenalBerlinWire.Result(Some("Solo"), Nil, None, Nil, None, None, None, None, None, None, None, None))
  }

  it should "read a field of another type as absent, and a body without the envelope as no documents" in {
    val odd = decoded(Json.arr(First ++ Json.obj("location" -> 7, "title" -> 3, "image" -> "x", "director" -> Json.arr())), pagination = JsString("x"))
    odd.numberOfPages shouldBe None
    (odd.results.map(r => (r.title, r.location, r.imageSrc, r.director))) shouldBe Seq((None, Nil, None, None))
    Json.obj("content" -> 1).as[ArsenalBerlinWire.Documents](using ArsenalBerlinWire.documentsReads) shouldBe ArsenalBerlinWire.Documents(None, Nil)
  }
}
