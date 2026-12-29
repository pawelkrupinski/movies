package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.JsObject

import java.time.LocalDate

/** [[FilmFormat.tokensToStrip]] held to the vectors iOS's and Android's `FormatTokenFilter` tests read too
 *  (`test/resources/format-token-strip.json`), so the three platforms drop the same tokens from a pill. */
class FilmFormatSpec extends AnyFlatSpec with Matchers {

  private val table = SlotFormatVectors.table("format-token-strip.json")

  private def film(formats: Seq[String]): FilmSchedule = SlotFormatVectors.film(formats, LocalDate.of(2026, 11, 22))

  "FilmFormat" should "name the dimensions and the implied one the shared vectors do" in {
    FilmFormat.DimensionTokens shouldBe (table \ "dimensionTokens").as[Set[String]]
    FilmFormat.ImpliedDimension shouldBe (table \ "impliedDimension").as[String]
  }

  for row <- (table \ "cases").as[Seq[JsObject]] do {
    val name = (row \ "name").as[String]
    it should s"strip as the shared vectors say: $name" in {
      FilmFormat.tokensToStrip(film((row \ "formats").as[Seq[String]]), (row \ "impliedVersion").asOpt[String]) shouldBe
        (row \ "strip").as[Set[String]]
    }
  }
}
