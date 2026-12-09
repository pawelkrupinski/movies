package controllers

import java.time.Instant

import play.api.mvc.{Result, Results}
import services.review.{LabelRow, ReviewAnswers, ReviewCard, ReviewCluster, ReviewPage}

/**
 * A review page of cards (`review.scala.html`): the clusters selected, the answered ones hidden unless asked for,
 * `limit` of them as cards, with the answers' progress and every notice -- the failed reads, the labels file's and
 * `notices`, why the pages may be empty or answers not kept (no mirror, answers in memory).
 */
final class ReviewCardsPage(answers: ReviewAnswers, reads: ReviewReads, notices: Seq[String]) {

  def render(page: ReviewPage, country: Option[String], selected: Seq[(ReviewCluster, Option[Instant])], limit: Int,
             showAnswered: AnsweredCards, errors: Seq[String], controls: ReviewView.Controls, labelsRead: (Seq[LabelRow], Option[String]),
             // what the page adds to each card: the queue's rank, the Agent-judged tab's take
             dress: ReviewCard => ReviewCard): Result = {
    val index          = new ReviewAnswers.Index(answers.current())
    val (labels, labelsError) = labelsRead
    val choice         = ReviewCardsPage.choose(selected, index.answerFor(_).isDefined, showAnswered, limit)
    val cards          = reads.cards(choice.shown, labels, index).map(dress)
    val view           = ReviewCardsPage.view(page, country, choice, cards, showAnswered, limit, controls, errors ++ labelsError ++ notices)
    Results.Ok(views.html.review(view)).withHeaders("Content-Security-Policy" -> controllers.CspFilter.WithGoogleFonts)
  }
}

object ReviewCardsPage {

  /** Which of the `selected` clusters the page lists: the open ones (every one when `showAnswered` is [[AnsweredCards.Shown]]), the first `limit`
   *  of them as `shown`, with how many are answered and how many the answered ones hide. */
  final case class Choice(shown: Seq[(ReviewCluster, Option[Instant])], open: Int, answeredHidden: Int, answered: Int)

  def choose(selected: Seq[(ReviewCluster, Option[Instant])], isAnswered: ReviewCluster => Boolean, showAnswered: AnsweredCards,
             limit: Int): Choice = {
    val (done, notDone) = selected.partition { case (cluster, _) => isAnswered(cluster) }
    val open            = if (showAnswered == AnsweredCards.Shown) selected else notDone
    Choice(open.take(limit), open.size, selected.size - open.size, done.size)
  }

  /** The page's view: the cards in the order chosen, "all" for no country. */
  def view(page: ReviewPage, country: Option[String], choice: Choice, cards: Seq[ReviewCard], showAnswered: AnsweredCards, limit: Int,
           controls: ReviewView.Controls, notices: Seq[String]): ReviewView = {
    val order = choice.shown.map(_._1.id).zipWithIndex.toMap
    ReviewView(page, country.getOrElse("all"), cards.sortBy(card => order(card.cluster.id)), total = choice.open,
      answeredHidden = choice.answeredHidden, choice.answered, showAnswered, limit, controls, notices)
  }
}
