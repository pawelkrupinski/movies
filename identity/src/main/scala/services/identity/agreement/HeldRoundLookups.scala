package services.identity.agreement

import models.TmdbId
import services.identity.{AnswerSnapshot, AnswerSource, IdentityLookups}
import services.identity.measures.Listing
import services.identity.vocabulary.CandidateQuery

/** Lookups a decision reads over what it holds ([[HeldAnswers]]), each of its resolver's candidate rounds held whole
 *  before it is asked -- the pages' presence first ([[fetch]]: which pages a round asks follows from them), then the
 *  pages, searches and records the round announces ([[prefetch]]) -- so a round not held yet is read in one, not one a
 *  question: a family's resolve ([[FamilyLookups]]), and TMDB's and the venues' lookups as a decision holds them
 *  ([[HeldLookups]]). `hold` holds a round of keys `K`; each names which keys its questions are. */
abstract class HeldRoundLookups[K](hold: Iterable[K] => Unit) extends IdentityLookups {
  /** The key of whether `listing` has a venue page. */
  protected def presenceOf(listing: Listing): K
  /** The keys a round's announced questions read: its pages', its searches', its records'. */
  protected def roundOf(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Iterable[K]

  /** A round, every page's presence held first. */
  final override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    hold(questions.pages.map(presenceOf))
    super.fetch(questions)
  }
  /** A round's questions, announced: each answer they ask held. */
  final override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit =
    hold(roundOf(queries, films, details))
}
