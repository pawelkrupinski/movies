package services.identity.agreement

import models.TmdbId
import services.identity.vocabulary.toAnswer
import services.identity.vocabulary.Answer
import services.identity.measures.Listing
import services.identity.{Acceptance, IdentityCalibration, IdentityResolver}
import services.titles.TitleNormalizer

/** One family's own identification of a cluster: the resolver itself, under the stage's `normalizer` and the family's
 *  `calibration`, over that family's answers ([[verdict]]), and the film its evidence leans to where it took none
 *  ([[leaningOf]]) -- what the families' agreement ([[Agreement]]) then weighs, family by family. */
final class FamilyIdentification(normalizer: TitleNormalizer, calibration: IdentityCalibration) {

  /** The film `source`'s family identifies `listings` as ([[decided]]), each of its answers and the venues' pages read
   *  once, in the resolve's rounds ([[FamilyResolveKeys.resolved]]). */
  def verdict(listings: Seq[Listing], source: FamilyResolveKeys.Source): Answer[FamilyVerdict] =
    resolved(listings, source)._1

  /** [[verdict]], with the answers it read, each by its key: its receipt ([[FamilyVerdicts]]). */
  def resolved(listings: Seq[Listing], source: FamilyResolveKeys.Source): (Answer[FamilyVerdict], Map[HeldAnswers.Key[?], Any]) =
    FamilyResolveKeys.resolved(source)(decided(listings, _))

  /** The film the family whose answers are `held` identifies `listings` as — the resolver itself over the family's
   *  answers, as the experiment ran it — or none, with every record it weighed; `Unknown` while a question it asked is not
   *  answered yet. A function of what it reads of `held`. */
  def decided(listings: Seq[Listing], held: FamilyResolveKeys.Held): Answer[FamilyVerdict] = {
    val lookups = new FamilyLookups(held, listings.flatMap(l => Seq(l.title, l.rawTitle, l.cleanTitle) ++ l.originalTitle ++ l.searchTitle).distinct)
    verdictOf(IdentityResolver.resolveScored(listings, lookups, normalizer, calibration), lookups, held)
  }

  /** What the family's resolve `scored` (over `lookups`, its answers `held`) comes to: the one film it took, else none,
   *  with what it leans to. */
  private def verdictOf(scored: IdentityResolver.Scored, lookups: FamilyLookups, held: FamilyResolveKeys.Held): Answer[FamilyVerdict] = {
    val resolution = scored.resolution
    if resolution.unknownQueries > 0 || resolution.unknownFilms > 0 then Answer.Unknown
    else resolution.decisions.flatMap(_.film).distinct match {
      case Seq(number) =>
        (for  id <- lookups.idOf(number); answered <- held.record(id).answered; record <- answered 
          yield FamilyVerdict(held.family, Some(FamilyPick(held.family, id, record)), lookups.weighed))
          .toAnswer
      case _ => // none, or the family splits the cluster: no one film
        Answer.Known(FamilyVerdict(held.family, None, lookups.weighed, leaningOf(scored.evidence, lookups, held)))
    }
  }

  /** The film a family's evidence LEANS to though it took none: on every listing, its best undenied candidate, at
   *  [[services.identity.Acceptance.LeanMargin]] times the runner-up's probability — the model's own lean
   *  (`Acceptance.leaning`) over the family's search. Never a pick: leans complete a quorum beside a taker, and
   *  a lean to another film is what makes a family's having weighed the film turning it down (PL "Sukienka": RT weighed
   *  "The Dress" at 6.0%, its runner-up at 2.7%; Tempo's IMDb weighed "Tempo" at 2.9% under "Old" at 33.0%). */
  private def leaningOf(nodes: Seq[IdentityResolver.NodeEvidence], lookups: FamilyLookups, held: FamilyResolveKeys.Held): Option[SourceRecord] =
    FamilyIdentification.leaningFilm(nodes).flatMap(number => lookups.idOf(number).flatMap(id => held.record(id).answered.flatten))
}

private[agreement] object FamilyIdentification {
  /** The one film every node's evidence leans to ([[leaningOf]]): its best undenied candidate, at
   *  [[services.identity.Acceptance.LeanMargin]] times the runner-up's probability; none where the nodes lean to
   *  different films or any leans to none. */
  def leaningFilm(nodes: Seq[IdentityResolver.NodeEvidence]): Option[TmdbId] =
    nodes.map { node =>
      val eligible = node.candidates.filterNot(_.denied).sortBy(-_.probability)
      eligible.headOption.filter(best => eligible.lift(1).forall(runnerUp => best.probability >= Acceptance.LeanMargin * runnerUp.probability)).map(_.tmdbId)
    }.distinct match {
      case Seq(Some(number)) => Some(number)
      case _                 => None
    }
}
