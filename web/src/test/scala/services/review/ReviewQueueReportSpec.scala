package services.review

import models.Country
import java.time.Instant
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ReviewQueueReportSpec extends AnyFlatSpec with Matchers {
  import ReviewFixtures.*

  private val source = new InMemoryReviewSource(Seq(heldDecision, vetoedDecision, nothingDecision, matchedDecision))
  private val noAnswers = new ReviewAnswers.Index(Nil)
  private val queued = ReviewQueueReport.queued(Country.Poland, source, new JudgedListings(Nil), noAnswers)

  "the queue report" should "queue only the clusters an answer would settle: a held and a vetoed one, not the matched or the candidate-less" in {
    queued.ranked.map(_._1.title) shouldBe Seq("FRANZ KAFKA", "Macbeth")
    (queued.clusters, queued.listings, queued.settledBy(1)) shouldBe ((2, 2, 1))
  }

  it should "drop a cluster already answered" in {
    val cluster  = queued.ranked.head._1
    val answered = new ReviewAnswers.Index(Seq(ReviewAnswer(cluster.id, "pl", ReviewPage.Queue, ReviewVerdict.Wrong, None, None,
      cluster.title, cluster.reviewMembers, "dev", Instant.parse("2026-10-06T08:00:00Z"))))
    ReviewQueueReport.unanswered(Country.Poland, queued.ranked, answered).ranked.map(_._1.title) shouldBe Seq("Macbeth")
  }

  it should "render a line per country and the merged totals with the shares" in {
    val rendered = ReviewQueueReport.render(Seq(queued, ReviewQueueReport.Queued(Country.Germany, Nil)), top = 1, answers = 1)
    rendered.linesIterator.toSeq shouldBe Seq(
      "review queue: clusters an answer settles a listing of, unanswered, by score (listings no label covers × P(resolver wrong))",
      "pl       2 clusters       2 listings; first 1 settle      1 (50%)",
      "de       0 clusters       0 listings; first 1 settle      0 (-)",
      "all      2 clusters       2 listings; each country's first 1 (1 answers) settle 1 (50%); the merged queue's first 1 settle 1 (50%)")
  }
}
