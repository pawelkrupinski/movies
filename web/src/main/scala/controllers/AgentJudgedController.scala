package controllers

import play.api.Mode
import play.api.mvc.*
import services.review.ReviewPage

/**
 * The dev-only Agent-judged review tab (`/debug/review/agent-judged`): every take awaiting the user's word
 * (`ReviewDigest.pending`, read by [[AgentJudgedTakes]]) -- the agents' judgements and the candidates they flagged -- as the review cards the other
 * tabs show: the listing's own facts, the film judged (TMDB's title, asked live, when the row files none), the films
 * the model weighed, and the agent's reason, the billing's other judgements and the identity-judge-cards evidence.
 * Answers are the other pages' ([[ReviewAnswerController]]). Production 404s every route here.
 */
class AgentJudgedController(cc: ControllerComponents, environment: Mode, takes: AgentJudgedTakes, reads: ReviewReads,
                            cards: AgentJudgedCards, pages: ReviewCardsPage)(using urls: SiteUrls) extends AbstractController(cc) {

  private def devOnly(result: => Result): Result = DevMode.gate(environment)(result)

  def agentJudged(country: Option[String], kind: Option[String], limit: Int, answered: AnsweredCards): Action[AnyContent] = Action.async {
    given scala.concurrent.ExecutionContext = cc.executionContext
    DevMode.gateAsync(environment) {
      for
        taken              <- takes.read(country, kind)
        (clusters, errors) <- reads.clustersOf(taken.items)
        selected            = ReviewQueues.Selected(clusters.map { case (c, _) => c -> None }, errors ++ taken.errors,
                                ReviewView.Controls.ofKind(taken.shownKind, taken.open), taken.labelsRead,
                                cards.dressed(clusters, taken.labelsRead._1, taken.judgeCards))
        page               <- pages.render(ReviewPage.Digest, country, selected, limit, answered)
      yield page
    }
  }

  /** The Agent-judged tab's old address. */
  def digestMoved(country: Option[String]): Action[AnyContent] = Action {
    devOnly(Redirect(urls.AgentJudgedController.agentJudged(country, None, ReviewView.DefaultLimit, AnsweredCards.Hidden)))
  }
}
