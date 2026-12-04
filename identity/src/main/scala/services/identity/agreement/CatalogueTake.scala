package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Dependency, Question, VoterFamily}

/** The CATALOGUE take of a cluster the families agreed on no film for ([[AgreementTakes.CatalogueTake]]): the film its
 *  listings' own catalogue ids name ([[Catalogue]]), read as its take's rounds hold them -- the catalogue's answers, the
 *  families' records, TMDB's finds and its title searches, where there is a TMDB (`hasTmdb`). */
private[agreement] final class CatalogueTake(hasTmdb: Boolean) {
  import HeldLookups.{HasPage, Page}

  /** The decision with the film its `listings`' catalogue ids name taken ([[Catalogue.take]]) — none while a question it
   *  needs is open, each noted to ask. Decided over what the take's rounds hold (`held`): the venue pages the listings
   *  state (their presence a round, then the pages), the catalogue's and the `families`' answers, TMDB's finds and the
   *  titles' picks ([[titlePicks]]). */
  def catalogued(decision: ResolverDecision, listings: Seq[Listing], families: Set[VoterFamily], held: HeldAnswers,
                 asked: mutable.Set[Question]): Option[ResolverDecision] = {
    // the venue pages the listings state, read only where a catalogue id is named ([[Catalogue.take]]'s `statedOf`)
    def stated: Seq[Listing] = {
      held.hold(listings.map(HasPage(Dependency.Via.Venues, _)))
      held.hold(listings.filter(listing => held(HasPage(Dependency.Via.Venues, listing))).map(Page(Dependency.Via.Venues, _)))
      listings.map(listing => AgreementEvidence.statedBy(listing, held(HasPage(Dependency.Via.Venues, listing)), held(Page(Dependency.Via.Venues, listing))))
    }
    Catalogue.take(listings, stated, new CatalogueKeys.Held(held), families, () => titlePicks(held, listings), asked,
      question => held(HeldAnswers.Attempted(question))).answered.flatten.map(taken(decision, _))
  }

  /** The films the listings' own titles pick ([[AgreementCandidates.titlePicks]]), their searches held in one round. */
  private def titlePicks(held: HeldAnswers, listings: Seq[Listing]): Set[Int] =
    if (!hasTmdb) Set.empty
    else {
      val searches = AgreementCandidates.titlePickQueries(listings).map(HeldLookups.Search(Dependency.Via.Tmdb, _))
      held.hold(searches)
      AgreementCandidates.titlePicks(listings, query => held(HeldLookups.Search(Dependency.Via.Tmdb, query)))
    }

  /** `decision` with the film the catalogue ids name `taken` — a fallback one where TMDB holds none. */
  private def taken(decision: ResolverDecision, taken: Catalogue.Taken): ResolverDecision =
    taken.film.fold(AgreementTakes.taking(decision)(ResolverDecision.Basis.Catalogue, taken.line,
      fallback = taken.fallback.map { case (source, id) => AgreementTakes.fallbackOn(source, id, taken.title, taken.year) }))(film =>
      AgreementTakes.taking(decision)(ResolverDecision.Basis.Catalogue, taken.line, film = Some(film)))
}
