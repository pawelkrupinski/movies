package controllers

import deploy.RepoFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import play.api.libs.json.{JsObject, Json}

import java.time.{LocalDate, LocalDateTime}

/** Pins the exact strings the shared formatters emit — these replaced inline
 *  duplicates in the controllers and Twirl partials, so the assertions capture
 *  the pre-refactor output byte-for-byte (the snapshot-stability guard). */
class CardFormatSpec extends AnyFlatSpec with Matchers {

  /** The `cases` of a vector file of `test/resources/`, which iOS and Android read too. */
  private def cases(file: String): Seq[JsObject] =
    (Json.parse(RepoFile.read(RepoFile.locate(s"test/resources/$file"))) \ "cases").as[Seq[JsObject]]

  "time" should "render a showtime clock as HH:mm" in {
    CardFormat.time(LocalDateTime.of(2026, 6, 4, 17, 30)) shouldBe "17:30"
    CardFormat.time(LocalDateTime.of(2026, 6, 4, 9, 5))   shouldBe "09:05"
    CardFormat.time(LocalDateTime.of(2026, 6, 4, 0, 0))   shouldBe "00:00"
  }

  "date" should "match DateFormatter's long Polish label" in {
    val d = LocalDate.of(2026, 6, 4)
    CardFormat.date(d, d, java.util.Locale.ENGLISH) shouldBe DateFormatter.format(d, d, java.util.Locale.ENGLISH)
  }

  it should "spell out the year only when the date is not in today's year" in {
    val d = LocalDate.of(2027, 1, 2)
    CardFormat.date(d, LocalDate.of(2027, 1, 1), java.util.Locale.ENGLISH) should not include "2027"
    CardFormat.date(d, LocalDate.of(2026, 12, 30), java.util.Locale.ENGLISH) should endWith (" 2027")
  }

  "runtimePill" should "render the shared vectors' text for every runtime" in {
    for row <- cases("runtime-format.json") do CardFormat.runtimePill((row \ "minutes").as[Int]) shouldBe (row \ "text").as[String]
  }

  "ratingScore" should "render the shared vectors' one-decimal text (under a Polish default too: CardFormatLocaleIntegrationSpec)" in {
    for row <- cases("rating-score.json") do CardFormat.ratingScore((row \ "score").as[Double]) shouldBe (row \ "text").as[String]
  }
}
