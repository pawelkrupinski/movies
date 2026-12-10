package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers

/** `WebHref` is an opaque String (CLAUDE.md, "Typed ids, not strings"): its URL at run time, so a template and the JSON
 *  writer see exactly the String they did, and an eta-reduced unwrap never meets a boxed value class. */
class WebHrefOpaqueSpec extends AnyFlatSpec with Matchers with OptionValues {
  "a WebHref" should "be its URL at run time" in {
    val href = WebHref.of("https://example.org/a b").value
    href.toString shouldBe "https://example.org/a b"
    val length: String => Int = _.length
    val ofHref: WebHref => Int = h => length(h.url)
    ofHref(href) shouldBe 23
    href.asciiEncoded.toString shouldBe "https://example.org/a%20b"
  }
}
