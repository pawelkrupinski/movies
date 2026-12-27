package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{__, Json}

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

  it should "treat no-break spaces (&nbsp;, U+2007, U+202F) as padding like any other space" in {
    JsonScalars.text(Json.toJson("\u00a0Dune\u00a0\u202f")) shouldBe Some("Dune")
    JsonScalars.text(Json.toJson("\u00a0\u2007\u202f")) shouldBe None
    Json.obj("x" -> "\u00a0x\u00a0").as(using WireReads.trimmedText("x")) shouldBe Some("x")
    Json.obj("x" -> "\u00a0").as(using WireReads.trimmedText("x")) shouldBe None
    Json.obj("x" -> Json.arr("\u00a0a\u00a0", "\u00a0")).as(using WireReads.trimmedStrings("x")) shouldBe Seq("a")
    Json.obj("x" -> "\u00a0a\u00a0, \u00a0,b").as(using WireReads.commaItems("x")) shouldBe Seq("a", "b")
    Json.obj("x" -> "\u00a0a\u00a0").as(using WireReads.trimmedTextAt(__ \ "x")) shouldBe Some("a")
    Json.toJson("\u00a085\u00a0").validate(using WireReads.numberOrText).asOpt shouldBe Some(85)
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
