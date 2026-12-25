package services.identity.measures

import services.identity.vocabulary.Question

/**
 * What a listing's take still waits on, the model's and the agreement's alike (docs/design/identity-questions.md, step
 * 2): the model's candidate queries with no answer yet (`modelGaps`, a count: the resolver keeps no more of them), the
 * agreement's open questions for its cluster and for its take's correction, and whether the agreement's fill waits on a
 * TMDB answer (`tmdb`, which it does not name). A take waiting on none of them is settled.
 */
final case class WaitingOn(modelGaps: Int, questions: Set[Question], tmdb: WaitingOn.TmdbWait) {
  def onTmdb: Boolean  = tmdb == WaitingOn.TmdbWait.Waiting
  def settled: Boolean = modelGaps == 0 && questions.isEmpty && !onTmdb
}

object WaitingOn {
  /** Whether the agreement's fill waits on a TMDB answer. */
  enum TmdbWait derives CanEqual { case Waiting, NotWaiting }

  /** What a decision the agreement does not wait on waits on: the model's gaps alone. */
  def model(decision: ResolverDecision): WaitingOn = WaitingOn(decision.unanswered, Set.empty, TmdbWait.NotWaiting)
}
