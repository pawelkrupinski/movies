package controllers

import deploy.RepoFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}
import tools.{ChildJvm, SuiteConfiguration}

/** The case of [[CardFormatSpec]] that needs a Polish default locale: in a child JVM of its own, since switching THIS
 *  JVM's default would turn every default-locale format in the suites running beside it Polish as well. */
class CardFormatLocaleIntegrationSpec extends AnyFlatSpec with Matchers with SuiteConfiguration {

  "ratingScore" should "render the shared vectors' text with a dot under a Polish default locale" in {
    val cases = (Json.parse(RepoFile.read(RepoFile.locate("test/resources/rating-score.json"))) \ "cases").as[Seq[JsObject]]
    val (exit, output) = ChildJvm(harness).run("controllers.PolishRatingScores", cases.map(row => (row \ "score").as[Double].toString),
                                      jvmArgs = Seq("-Duser.language=pl", "-Duser.country=PL"))
    withClue(output) { exit shouldBe 0 }
    output.trim shouldBe s"pl: ${cases.map(row => (row \ "text").as[String]).mkString(",")}"
  }
}

/** `ratingScore` of each argument, prefixed with the JVM's default language -- proof the child really ran under the
 *  locale it was started with. */
object PolishRatingScores {
  def main(args: Array[String]): Unit =
    println(s"${java.util.Locale.getDefault.getLanguage}: ${args.map(arg => CardFormat.ratingScore(arg.toDouble)).mkString(",")}")
}
