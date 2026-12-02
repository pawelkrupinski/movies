package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Question}

/** The CATALOGUE take of a cluster the families agreed on no film for ([[AgreementTakes.CatalogueTake]]): the film its
 *  listings' own catalogue ids name ([[Catalogue]]), read from the apply's answers through `evidence`
 *  ([[AgreementEvidence.answers]]) and the cluster's `candidates`' title picks. */
private[agreement] final class CatalogueTake(evidence: AgreementEvidence, candidates: AgreementCandidates) {
  /** The decision with the film its listings' catalogue ids name taken ([[Catalogue.take]]) — none while a question it
   *  needs is open, each noted to ask. */
  def catalogued(decision: ResolverDecision, listings: Seq[Listing], asked: mutable.Set[Question]): Option[ResolverDecision] =
    catalogueTake(listings, evidence.answers, asked).answered.flatten.map(taken(decision, _))

  /** [[Catalogue.take]] over `answers`: what it reads of them read before it decides, in rounds ([[CatalogueKeys.decidedOver]]). */
  private def catalogueTake(listings: Seq[Listing], answers: AgreementSnapshot, asked: mutable.Set[Question]): Answer[Option[Catalogue.Taken]] = {
    val stated = listings.map(evidence.asStated)
    CatalogueKeys.decidedOver(answers)(Catalogue.take(listings, stated, _, answers.families.keySet, () => candidates.titlePicks(listings), asked, evidence.attempted))
  }

  /** `decision` with the film the catalogue ids name `taken` — a fallback one where TMDB holds none. */
  private def taken(decision: ResolverDecision, taken: Catalogue.Taken): ResolverDecision =
    taken.film.fold(AgreementTakes.taking(decision)(ResolverDecision.Basis.Catalogue, taken.line,
      fallback = taken.fallback.map { case (source, id) => AgreementTakes.fallbackOn(source, id, taken.title, taken.year) }))(film =>
      AgreementTakes.taking(decision)(ResolverDecision.Basis.Catalogue, taken.line, film = Some(film)))
}
