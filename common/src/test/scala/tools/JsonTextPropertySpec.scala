package tools

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.SeededProperties

/** [[JsonText]] as rules over drawn bodies: text and bytes read alike, a document of the shape reads as what was
 *  written, a document of another shape is "not an A" (a decode error or none), a body that is no JSON is none — and
 *  only that, `read` telling the two apart where `decoded` folds them. */
class JsonTextPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genNumbers: Gen[Seq[Int]] = Gen.choose(0, 6).flatMap(Gen.listOfN(_, Gen.oneOf(Gen.choose(-99, 99), Gen.oneOf(0, Int.MinValue, Int.MaxValue))))

  /** Valid JSON that is no array of numbers. */
  private val genOtherShape: Gen[String] = Gen.oneOf(
    "{}", "null", "true", "\"text\"", "7", "[\"a\"]", "[1,\"2\"]", "[[1]]", "{\"a\":[1]}", "[1.5]", "[null]", "[1,2,{}]")

  /** No parse: truncated, markup, empty, trailing junk. */
  private val genNotJson: Gen[String] = Gen.oneOf(
    "", "<html>", "<!DOCTYPE html><title>x</title>", "[1,", "{\"a\":", "[1,2", "nope", "Access denied", "[1,2]]", "{'a':1}", "[1 2]", "\u0000")

  private def bytes(text: String): Array[Byte] = text.getBytes("UTF-8")

  private def written(xs: Seq[Int]): String = Json.stringify(Json.toJson(xs))

  "a body of the shape" should "decode to what was written, as text and as bytes, whitespace around it or not" in {
    forSeeded(Gen.zip(genNumbers, Gen.oneOf("", " ", "\n  "))) { (xs, pad) =>
      val text = pad + written(xs) + pad
      JsonText.decoded[Seq[Int]](text) shouldBe Some(xs)
      JsonText.decoded[Seq[Int]](bytes(text)) shouldBe Some(xs)
      JsonText.read[Seq[Int]](text).map(_.asOpt) shouldBe Some(Some(xs))
      JsonText.read[Seq[Int]](bytes(text)).map(_.asOpt) shouldBe Some(Some(xs))
    }
  }

  it should "decode its text as UTF-8 whichever bytes carry it, and escape sequences as the characters they name" in {
    forSeeded(Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.oneOf("ł", "日", "🎬", "é", "a", "\\u0142", "\"", "\\")))) { xs =>
      val text = Json.stringify(Json.toJson(xs))
      JsonText.decoded[Seq[String]](bytes(text)) shouldBe Some(xs)
      JsonText.decoded[Seq[String]](text) shouldBe Some(xs)
      JsonText.read[Seq[String]](bytes(text)).map(_.asOpt) shouldBe Some(Some(xs))
    }
    JsonText.decoded[Seq[String]]("[\"\\u0142\"]") shouldBe Some(Seq("ł"))
  }

  "a body of another shape" should "be JSON that does not decode: none from `decoded`, an error from `read`" in {
    forSeeded(genOtherShape) { text =>
      JsonText.decoded[Seq[Int]](text) shouldBe None
      JsonText.decoded[Seq[Int]](bytes(text)) shouldBe None
      JsonText.read[Seq[Int]](text).map(_.isError) shouldBe Some(true)
      JsonText.read[Seq[Int]](bytes(text)).map(_.isError) shouldBe Some(true)
    }
  }

  "a body that is no JSON" should "be none from both, never an exception" in {
    forSeeded(genNotJson) { text =>
      JsonText.decoded[Seq[Int]](text) shouldBe None
      JsonText.decoded[Seq[Int]](bytes(text)) shouldBe None
      JsonText.read[Seq[Int]](text) shouldBe None
      JsonText.read[Seq[Int]](bytes(text)) shouldBe None
    }
  }

  "text, bytes and the two readings" should "agree on every body" in {
    forSeeded(Gen.oneOf(genNumbers.map(written), genOtherShape, genNotJson)) { text =>
      JsonText.decoded[Seq[Int]](bytes(text)) shouldBe JsonText.decoded[Seq[Int]](text)
      JsonText.read[Seq[Int]](text).map(_.asOpt) shouldBe JsonText.read[Seq[Int]](bytes(text)).map(_.asOpt)
      JsonText.decoded[Seq[Int]](text) shouldBe JsonText.read[Seq[Int]](text).flatMap(_.asOpt)
    }
  }

  "orThrow" should "give a success's value and throw an error's JsResultException, whatever the value" in {
    forSeeded(Gen.zip(genNumbers, genOtherShape)) { (xs, other) =>
      JsonText.orThrow(JsSuccess(xs)) shouldBe xs
      JsonText.orThrow(JsonText.read[Seq[Int]](written(xs)).get) shouldBe xs
      a[JsResultException] should be thrownBy JsonText.orThrow(JsonText.read[Seq[Int]](other).get)
    }
  }

  it should "carry the decode's own errors in the exception" in {
    forSeeded(genOtherShape) { other =>
      val result = JsonText.read[Seq[Int]](other).get
      val thrown = the[JsResultException] thrownBy JsonText.orThrow(result)
      thrown.errors shouldBe result.asEither.left.getOrElse(Nil)
    }
  }
}
