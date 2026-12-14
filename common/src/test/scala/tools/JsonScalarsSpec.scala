package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The JSON scalar reads every scraper shares: a string field trimmed and absent when blank, a score
 *  published as a string or a number ([[WireReads.numberOrText]]). */
class JsonScalarsSpec extends AnyFlatSpec with Matchers {

  private val js = Json.obj("title" -> "  Dune ", "blank" -> "   ", "count" -> 3, "score" -> "94")

  "text" should "trim a string field, and give nothing for a missing, blank or non-string one" in {
    JsonScalars.text(js \ "title") shouldBe Some("Dune")
    JsonScalars.text(js \ "blank") shouldBe None
    JsonScalars.text(js \ "missing") shouldBe None
    JsonScalars.text(js \ "count") shouldBe None
    JsonScalars.text(Json.toJson(" x ")) shouldBe Some("x")
  }

  "WireReads.numberOrText" should "read a score published as a string or as a number, and nothing else" in {
    js.as(using WireReads.lenient[Int]("score")(using WireReads.numberOrText)) shouldBe Some(94)
    js.as(using WireReads.lenient[Int]("count")(using WireReads.numberOrText)) shouldBe Some(3)
    Json.toJson(" 85 ").validate(using WireReads.numberOrText).asOpt shouldBe Some(85)
    Json.toJson(94.7).validate(using WireReads.numberOrText).asOpt shouldBe Some(94)
    js.as(using WireReads.lenient[Int]("title")(using WireReads.numberOrText)) shouldBe None
    Json.arr(94).validate(using WireReads.numberOrText).isError shouldBe true
  }
}
