package services.review

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ScratchDirectories

import java.nio.charset.StandardCharsets
import java.nio.file.Files

/** The CLI's commands run over an in-memory answer store and review source: the `queue` report, the usage line, and the
 *  refusal of a command that needs the judgements file when none is named. */
class ReviewLabelsCliSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  import ReviewFixtures.*

  private def answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
  private val sources: Map[Country, ReviewSource] =
    Map(Country.Poland -> new InMemoryReviewSource(Seq(heldDecision, vetoedDecision)))
  private def labelsFile = {
    val file = tempFile("labels", ".tsv")
    Files.write(file, (LabelsTsv.Header + "\n").getBytes(StandardCharsets.UTF_8))
    file
  }

  "the queue command" should "report the queue of each country over the judgements file it is given" in {
    val report = ReviewLabelsCli.run(answers, List("queue", "1", "2"), sources, Some(labelsFile))
    report.linesIterator.toSeq.tail shouldBe Seq(
      "pl       2 clusters       2 listings; first 1 settle      1 (50%)",
      "all      2 clusters       2 listings; each country's first 1 (1 answers) settle 1 (50%); the merged queue's first 2 settle 2 (100%)")
  }

  it should "refuse to run with no judgements file named" in {
    the[RuntimeException] thrownBy ReviewLabelsCli.run(answers, List("queue"), sources) should have message
      "no judgements file: set REVIEW_LABELS_FILE (scripts/review-server does) or pass the path"
  }

  "an unknown command" should "print the usage" in {
    ReviewLabelsCli.run(answers, List("frobnicate")) should startWith("usage: ReviewLabelsCli import")
  }
}
