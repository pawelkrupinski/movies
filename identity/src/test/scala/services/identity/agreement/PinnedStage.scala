package services.identity.agreement

import models.{ImdbId, TmdbId}
import services.identity.{IdentityCalibration, IdentityLookups}
import services.identity.vocabulary.{Answer, CatalogueAnswers, PosterAnswers, Question, VoterFamily}
import services.movies.SingleCountryNormalizer

/** The agreement stage as the identity specs build it: over the default country's normalizer, the resolver's calibration and the
 *  pinned clock, TMDB's film for an IMDb id a gap-free "none" unless a case says otherwise. */
object PinnedStage {
  def apply(families: Map[VoterFamily, FamilyAnswers], venuePages: IdentityLookups, stored: AgreementVerdicts,
            tmdbOf: ImdbId => Answer[Option[TmdbId]] = _ => Answer.Known(None),
            ask: Set[Question] => Unit = _ => (),
            metrics: AgreementStage.Metrics = AgreementStage.Metrics.Silent,
            changes: AnswerChanges = AnswerChanges.Unknown,
            posters: PosterAnswers = PosterAnswers.Silent,
            tmdb: Option[IdentityLookups] = None,
            identities: Seq[VoterFamily] = Nil,
            rules: UnifiedRules = UnifiedRules.resolver,
            catalogue: CatalogueAnswers = CatalogueAnswers.Silent,
            correctionPostersAtOnce: Int = AgreementStage.CorrectionPostersAtOnce,
            backfillPerApply: Int = AgreementStage.BackfillPerApply,
            askNow: AgreementStage.AskNow = AgreementStage.AskNow.Never,
            attempted: Question => Boolean = _ => false,
            givenUp: Question => Boolean = _ => true,
            attemptsMarked: Option[() => Long] = None): AgreementStage =
    AgreementStageFixture(families, venuePages, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver, tmdbOf = tmdbOf, stored,
      ask = ask, metrics = metrics, clock = _root_.tools.SpecClock.Pinned, changes = changes, posters = posters, tmdb = tmdb, identities = identities,
      rules = rules, catalogue = catalogue, correctionPostersAtOnce = correctionPostersAtOnce, backfillPerApply = backfillPerApply,
      askNow = askNow, attempted = attempted, givenUp = givenUp, attemptsMarked = attemptsMarked)
}
