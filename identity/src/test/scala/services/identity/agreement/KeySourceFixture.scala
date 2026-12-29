package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.vocabulary.{Answer, CatalogueAnswers, PosterAnswers, Question}

/** A decision's source ([[KeySource]]) over the lookups a spec hands it -- the venues' and, held, TMDB's -- its question
 *  memory answering every `attempted` the same, and the answers a decision reads of it, in rounds ([[HeldAnswers]]). */
private[agreement] object KeySourceFixture {
  def over(venues: IdentityLookups, tmdb: Option[IdentityLookups] = None, attempted: Boolean = false): KeySource = {
    val (venuePages, tmdbLookups, attemptedAnswer) = (venues, tmdb, attempted)
    new KeySource {
      val answers   = new AgreementSnapshot(Map.empty, PosterAnswers.Silent, CatalogueAnswers.Silent, _ => Answer.Known(None), tmdbLookups)
      val venues    = venuePages
      val tmdbReads = new TmdbReadTracking
      def wasAttempted(question: Question): Boolean = attemptedAnswer
      def wasTried(question: Question): Boolean     = false
    }
  }

  /** What `decide` comes to over what it reads of `source`. */
  def decided[A](source: KeySource)(decide: HeldAnswers => A): A = HeldAnswers.rounds(KeySource.read(source))(decide)._1
}
