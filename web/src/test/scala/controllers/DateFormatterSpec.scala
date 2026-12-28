package controllers

import deploy.RepoFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}

import java.time.LocalDate
import java.util.Locale

/** [[DateFormatter.format]] held to the vectors iOS's `DateLabel`, Android's and the page's `formatDateLabel` read too
 *  (`test/resources/date-label.json`), so a day header reads alike on every client. */
class DateFormatterSpec extends AnyFlatSpec with Matchers {

  private val vectors = Json.parse(RepoFile.read(RepoFile.locate("test/resources/date-label.json"))).as[JsObject]

  "DateFormatter" should "label every date in every language as the shared vectors do" in {
    val today = LocalDate.of((vectors \ "currentYear").as[Int], 6, 15)
    for c <- (vectors \ "cases").as[Seq[JsObject]]; (language, label) <- (c \ "labels").as[Map[String, String]] do
      withClue(s"${(c \ "date").as[String]} in $language: ") {
        DateFormatter.format(LocalDate.parse((c \ "date").as[String]), today, Locale.forLanguageTag(language)) shouldBe label
      }
  }
}
