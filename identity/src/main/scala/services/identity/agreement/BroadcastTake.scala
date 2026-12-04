package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, ListingShape, ResolverDecision, SourceReliability}
import services.identity.vocabulary.{Dependency, Question}

/** The BROADCAST take of a cluster the families agreed on no film for ([[AgreementTakes.BroadcastTake]]): the one record
 *  of the billed stage work broadcast on one of its screening days ([[Broadcast]]), of the TMDB films the cluster's
 *  candidates reach, read as its take's rounds hold them; the families' house productions those of `evidence`'s
 *  families, in their order, and its resolver's evidence nodes ([[AgreementEvidence.nodesOf]]). */
private[agreement] final class BroadcastTake(evidence: AgreementEvidence) {

  /** The decision with the one record the cluster's screening days name taken ([[Broadcast]]): of the TMDB films its own
   *  evidence reaches ([[CorrectionKeySource.Candidates]], and those it reaches [[uncatalogued]]), none denied — none
   *  while one of their records is not known yet, nor while a record of the billed work states no day only because the
   *  store filed it with its year alone: that record is noted in `asked`, to be read again. Decided over what the take's
   *  rounds hold (`held`): the records a round at once, the venue pages, the house productions and the release days
   *  ([[FillAnswers]], as the fill's broadcast signal reads them), each hit's title read by `bills` (made for the take:
   *  [[AgreementCandidates.billedOnce]]). */
  def broadcast(decision: ResolverDecision, cluster: AgreementEvidence.Cluster, held: HeldAnswers, asked: mutable.Set[Question],
                bills: String => Boolean): Option[ResolverDecision] =
    Option.when(evidence.hasTmdb && Broadcast.onScreeningDays(cluster.listings))(cluster.listings).flatMap { listings =>
      // what the broadcast join reads besides the records, noted in no receipt: a take keeps none
      val reads   = new FillAnswers(held, receipt = None)
      val films   = (held(CorrectionKeySource.Candidates(cluster)).films ++ uncatalogued(listings, held)).distinct
      held.hold(films.map(HeldLookups.Record(Dependency.Via.Tmdb, _)))
      val records = films.map(film => film -> held(HeldLookups.Record(Dependency.Via.Tmdb, film)))
      // a record given up on is decided without (fix 4b); one not answered yet holds the join
      Option.when(!records.exists(_._2.isAwaited))(records.flatMap { case (film, record) => record.answered.flatten.map(film -> _) })
        .flatMap { known =>
          // the venue pages every listing's billing reads, one round for all: a round a page re-ran the join over every
          // listing's billing before it (DE 2026-12-04)
          if (Broadcast.readsBilling(listings)) reads.holdPages(listings)
          // a record of the billed work holding only its year is read again before the day decides: it might be the one
          Broadcast.take(listings, reads.measured, known, () => reads.productions(listings, evidence.families, asked, bills))(reads.undated)
            .left.map(asked ++= _.map(Question.Record(_))).toOption.flatten
        }
        .map(taken => AgreementTakes.taking(decision)(ResolverDecision.Basis.Broadcast, taken.line, film = Some(taken.film)))
    }

  /** The candidates of a relay whose listings link a listings site's catalogue entry as their page, read as the venues
   *  bill them — the entry's facts left out ([[CatalogueBlind]]): Flicks links an encore to an old season's page, whose
   *  year denies the broadcast's record before its day is read (UK "MetOpera: Samson et Dalila", 8 December 2026, linked
   *  to the 2018–19 page). None for a cluster whose listings bill no stage work or link no such page, nor while a page,
   *  search or record the resolver's evidence reads is a gap: the films its evidence nodes reach, none denied and no
   *  fallback id, over TMDB's lookups as `held` holds them ([[HeldLookups.knownIn]]). */
  private def uncatalogued(listings: Seq[Listing], held: HeldAnswers): Seq[Int] =
    // the cheap check first: every round of a take asks it
    if (!listings.exists(_.page.exists(SourceReliability.listingsSiteEntry)) || !listings.exists(ListingShape.stagesAWork)) Nil
    else HeldLookups.knownIn(held)(tmdb => ClusterCandidates.filmsOf(evidence.nodesOf(listings, new CatalogueBlind(tmdb)))).value.getOrElse(Nil)
}
