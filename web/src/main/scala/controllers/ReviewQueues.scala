package controllers

import java.time.{Clock, Instant}

import scala.concurrent.{ExecutionContext, Future}
import scala.util.Try

import services.review.{DecisionScope, JudgedListings, LabelRow, ReviewCard, ReviewCluster, ReviewPriority, ReviewSelection, ReviewSource}

/** The clusters each dev-only review queue selects ([[ReviewQueueController]]): the unmatched ranked by what an
 *  answer settles, those the resolver rated matchable and still left, and those it matched lately. */
final class ReviewQueues(reads: ReviewReads, labels: ReviewLabels, clock: Clock) {
  import ReviewQueues.Selected

  private given ExecutionContext = ExecutionContext.parasitic

  /** Each country's clusters ranked against what it serves, the countries side by side, then merged by the same order. */
  def queue(country: Option[String]): Future[Selected] = {
    val labelsRead = labels.read()
    val judged     = new JudgedListings(labelsRead._1)
    reads.chosenOf(reads.countriesOf(country), DecisionScope.Every)(c => clusters =>
      ReviewSource.offThread(ReviewSelection.queue(clusters, reads.sourceOf(c).served(), judged)))
      .map { case (chosen, errors) => ReviewQueues.ranked(chosen, errors, labelsRead) }
  }

  def matchable(country: Option[String], min: Double, basis: Option[String]): Future[Selected] = {
    val labelsRead = labels.read()
    reads.clustersOf(reads.countriesOf(country), DecisionScope.UnmatchedFamilies).map { case (clusters, errors) =>
      val (matchable, controls) = ReviewView.matchable(clusters, min, basis)
      Selected(matchable.map(_ -> None), errors, controls, labelsRead, identity)
    }
  }

  def recent(country: Option[String], hours: Int): Future[Selected] = {
    val countries = reads.countriesOf(country)
    val since     = clock.instant().minusSeconds(hours.toLong * 3600)
    val labelsRead = labels.read()
    // the slot times read while the decisions are: neither waits on the other
    val updating  = countries.map(c => c -> ReviewSource.offThread(Try(reads.sourceOf(c).updatedSince(since)))).toMap
    // each country's clusters chosen by its own slot times, the countries side by side: no merged corpus is built
    reads.chosenOf(countries, DecisionScope.Every)(c => clusters =>
      updating(c).map(slotTimes => ReviewSelection.recent(clusters, slotTimes.getOrElse(Map.empty), since)))
      .map { case (chosen, errors) =>
        Selected(ReviewSelection.byConfidence(chosen).map { case (c, at) => c -> Some(at) }, errors,
          ReviewView.Controls.ofHours(hours), labelsRead, identity)
      }
  }
}

object ReviewQueues {
  /** The chosen clusters in the queue's order (most settled first), each card carrying its priority. */
  private[controllers] def ranked(chosen: Seq[(ReviewCluster, ReviewPriority)], errors: Seq[String],
                                  labelsRead: (Seq[LabelRow], Option[String])): Selected = {
    val ordered    = chosen.sortBy { case (c, p) => (-p.score, -p.listings, c.title) }
    val priorities = ordered.map { case (c, p) => c.id -> p }.toMap
    Selected(ordered.map(_._1 -> None), errors, ReviewView.Controls.none, labelsRead,
      card => card.withPriority(priorities.get(card.cluster.id)))
  }

  /** What a queue selected, the reads that failed, the page's controls, the labels file as read, and what the page adds
   *  to each card. */
  final case class Selected(clusters: Seq[(ReviewCluster, Option[Instant])], errors: Seq[String], controls: ReviewView.Controls,
                            labelsRead: (Seq[LabelRow], Option[String]), dress: ReviewCard => ReviewCard)
}
