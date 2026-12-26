package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The share card's director label per UI language (the web's own messages hold it to the same words: web's `ShareCardTextSpec`). */
class ShareCardTextSpec extends AnyFlatSpec with Matchers {

  "The share card's director label" should "be Polish, German or English by the language, English for any other" in {
    ShareCardText.directorLabel("pl") shouldBe "Reżyseria"
    ShareCardText.directorLabel("de") shouldBe "Regie"
    ShareCardText.directorLabel("en") shouldBe "Director"
    ShareCardText.directorLabel("es") shouldBe "Director"
    ShareCardText.directorLabel("") shouldBe "Director"
  }
}
