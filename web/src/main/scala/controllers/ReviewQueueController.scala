package controllers

import play.api.Mode
import play.api.mvc.*
import services.review.ReviewPage

/**
 * The dev-only identity review queues (`/debug/review`, `/matchable`, `/recent`): the clusters the resolver left
 * unmatched ranked by what an answer settles, those it rated matchable and still left, and those it matched lately --
 * each a card with the venues' own facts, the films it weighed, its explanation, and the answer buttons
 * ([[ReviewAnswerController]] keeps the answers). What each queue selects is [[ReviewQueues]]'. Production 404s every route here, like the rest of `/debug`.
 */
class ReviewQueueController(cc: ControllerComponents, environment: Mode, queues: ReviewQueues, pages: ReviewCardsPage)
  extends AbstractController(cc) {

  private given scala.concurrent.ExecutionContext = cc.executionContext

  /** The `page` of what `selected` selects, rendered once its reads answer; production 404s without reading. */
  private def devOnly(page: ReviewPage, country: Option[String], limit: Int, answered: AnsweredCards)
                     (selected: => scala.concurrent.Future[ReviewQueues.Selected]): Action[AnyContent] = Action.async {
    DevMode.gateAsync(environment)(selected.flatMap(pages.render(page, country, _, limit, answered)))
  }

  def queue(country: Option[String], limit: Int, answered: AnsweredCards): Action[AnyContent] =
    devOnly(ReviewPage.Queue, country, limit, answered)(queues.queue(country))

  def matchable(country: Option[String], min: Double, basis: Option[String], limit: Int, answered: AnsweredCards): Action[AnyContent] =
    devOnly(ReviewPage.Matchable, country, limit, answered)(queues.matchable(country, min, basis))

  def recent(country: Option[String], hours: Int, limit: Int, answered: AnsweredCards): Action[AnyContent] =
    devOnly(ReviewPage.Recent, country, limit, answered)(queues.recent(country, hours))
}
