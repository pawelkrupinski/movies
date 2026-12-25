package services.review

import java.time.Instant

import scala.concurrent.{ExecutionContext, Future}

/** Builds the cards of the clusters on screen — and reads only theirs ([[ReviewCardFacts]]). */
object ReviewCards {
  /** How many of a cast's names a card shows before folding the rest behind "+N more". */
  val CastShown = 5

  def build(source: ReviewSource, clusters: Seq[(ReviewCluster, Option[Instant])], labels: Seq[LabelRow],
            answers: ReviewAnswers.Index): Future[Seq[ReviewCard]] =
    ReviewCardFacts.read(source, clusters).map(facts =>
      clusters.map { case (cluster, at) => card(cluster, at, facts, labels, answers) })(using ExecutionContext.parasitic)

  /** One cluster's card over the facts read: its members, the labels that judge a member of it, and its answer. */
  private[review] def card(cluster: ReviewCluster, at: Option[Instant], facts: ReviewCardFacts, labels: Seq[LabelRow],
                           answers: ReviewAnswers.Index): ReviewCard = {
    val code = cluster.country.code
    val overlay = labels.filter(l => l.country == code &&
      cluster.members.exists(m => m.rawTitle == l.rawTitle && (l.venue == "*" || l.venue == m.venue)))
    ReviewCard(cluster, cluster.members.map(facts.member), facts.films, overlay, answers.answerFor(cluster), at)
  }
}
