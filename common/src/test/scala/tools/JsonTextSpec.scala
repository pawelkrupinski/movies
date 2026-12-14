package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** [[JsonText]] tells a body that is no JSON from one that is JSON of another shape, for a string and for bytes alike. */
class JsonTextSpec extends AnyFlatSpec with Matchers {
  "decoded" should "give the value of a body of the shape, for text and bytes" in {
    JsonText.decoded[Seq[Int]]("[1,2]") shouldBe Some(Seq(1, 2))
    JsonText.decoded[Seq[Int]]("[1,2]".getBytes("UTF-8")) shouldBe Some(Seq(1, 2))
  }

  it should "give none for a body of another shape and for a body that is no JSON" in {
    JsonText.decoded[Seq[Int]]("{}") shouldBe None
    JsonText.decoded[Seq[Int]]("<html>") shouldBe None
    JsonText.decoded[Seq[Int]]("<html>".getBytes("UTF-8")) shouldBe None
  }

  "read" should "give the decode's own result for JSON, a success or an error" in {
    JsonText.read[Seq[Int]]("[1]").map(_.asOpt) shouldBe Some(Some(Seq(1)))
    JsonText.read[Seq[Int]]("[1]".getBytes("UTF-8")).map(_.asOpt) shouldBe Some(Some(Seq(1)))
    JsonText.read[Seq[Int]]("{}").map(_.isError) shouldBe Some(true)
  }

  "orThrow" should "give a success's value and throw an error's JsResultException" in {
    JsonText.orThrow(JsSuccess(3)) shouldBe 3
    a[JsResultException] should be thrownBy JsonText.orThrow(JsonText.read[Seq[Int]]("{}").get)
  }

  "read" should "give none for a body that is no JSON" in {
    JsonText.read[Seq[Int]]("<html>") shouldBe None
    JsonText.read[Seq[Int]]("<html>".getBytes("UTF-8")) shouldBe None
  }
}
