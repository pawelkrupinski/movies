package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

/** The FILL take of a cluster the families agreed on no film for ([[AgreementTakes.FillTake]]): the film the first
 *  selected unified fill rule takes ([[filled]], filed with the families' verdict), taken unless a venue poster vetoes
 *  it or the venue's synopsis refuses it (`venueText`, [[VenueText.synopsisAgainst]]) — read through `evidence`
 *  ([[AgreementEvidence]]), by the selected `rules`. */
private[agreement] final class FillTake(evidence: AgreementEvidence, rules: services.identity.agreement.UnifiedRules, venueText: VenueText) {
  /** The film the first selected FILL rule takes for a cluster the families agreed on nothing for
   *  ([[services.identity.agreement.UnifiedRules.filled]] over [[services.identity.agreement.UnifiedEvidence.contenders]]: the cluster's own
   *  TMDB candidates, none denied, and the films the families took or lean to) — `Unknown` while a TMDB answer the
   *  cluster's candidates need is a gap. The venue posters' veto is read when it is taken ([[filledTake]]). Decided over
   *  what `held` holds -- TMDB's lookups ([[HeldLookups]], [[FillAnswers]]), the venues' pages, the families' answers, the question
   *  memory's attempts -- a function of what it reads, with the receipt it noted (the verdict's) and the gaps it met. */
  def filled(decision: ResolverDecision)(held: HeldAnswers, unfilled: FillTake.Unfilled): Noted[Answer[Option[StoredFill]]] =
    if (rules.fill.isEmpty || !evidence.hasTmdb) Noted(Answer.Known(None))
    else {
      val nodes = held(ResolveKeys.Nodes)
      nodes.value.fold(nodes.copy(value = Answer.Unknown: Answer[Option[StoredFill]]))(filledOver(decision, held, unfilled, _, nodes.reads))
    }

  /** The fill over the cluster's evidence `nodes` (read noting `nodesRead`), what else it reads held in `held`. */
  private def filledOver(decision: ResolverDecision, held: HeldAnswers, unfilled: FillTake.Unfilled,
                         nodes: Seq[services.identity.IdentityResolver.NodeEvidence], nodesRead: Map[Dependency, Long]): Noted[Answer[Option[StoredFill]]] = {
    val receipt = mutable.Map.from(nodesRead)
    val asked   = mutable.Set.empty[Question]
    val reads   = new FillAnswers(held, receipt)
    import unfilled.listings
    // the `broadcast.take` signal read as the stage's own take reads the join: the same productions, the same wait
    val cluster = UnifiedEvidence.ClusterEvidence(listings, decision, nodes, unfilled.verdicts, Nil, _ => None, unfilled.thisYear,
      unfilled.stated, Some(reads.measured), VenueText.names(listings, reads.page), reads.castOf,
      productions = () => reads.productions(listings, unfilled.families, asked),
      undated = reads.undated)
    val fill    = rules.filled(UnifiedEvidence.contenders(cluster)).map { case (film, rule) => StoredFill(rule, film.tmdb, film.imdb, rules.explain(film, rule)) }
    Noted(Answer.Known(fill), asked.toSet, receipt.toMap)
  }

  /** The decision of the cluster `id` (its `listings` digesting to `digest`) with the film a fill rule took on its
   *  families' `verdict` — pending while TMDB was not asked about its IMDb id yet or the venue posters are not all hashed,
   *  and not taken when a venue poster names another candidate ([[services.identity.measures.PosterEvidence.veto]]) or
   *  the venue's synopsis another's description. TMDB's find of its IMDb id read as its take's rounds hold it (`held`,
   *  [[AgreementEvidence.filmNamed]]). */
  def filledTake(decision: ResolverDecision, id: String, digest: Long, listings: Seq[Listing], verdict: StoredVerdict,
           held: HeldAnswers, finding: mutable.Set[Question], distances: AgreementTakes.Distances): Option[ResolverDecision] =
    verdict.filled.flatMap { fill =>
      // a find given up on (Failed) names no TMDB film: the fill stands on its IMDb id (fix 4: decided on, never awaited);
      // one not answered yet (Unknown) takes nothing
      AgreementEvidence.filmNamed(held)(fill.tmdb, fill.imdb, finding).failedAs(None).answered.flatMap { tmdbFilm =>
        Take.screened(tmdbFilm, distances, film => venueText.synopsisAgainst(id, digest, listings, film))(()) match {
          case Take.Taken(_) => FillTake.taken(decision, fill, tmdbFilm)
          case _             => None
        }
      }
    }
}

private[agreement] object FillTake {
  import AgreementTakes.taking

  /** `decision` taking the film a `fill` names: TMDB's (`tmdbFilm`, when its find named one), else the fill's IMDb id as a fallback. */
  def taken(decision: ResolverDecision, fill: StoredFill, tmdbFilm: Option[Int]): Option[ResolverDecision] = {
    val rule = Some(s"fill:${fill.rule}")
    tmdbFilm.map(id => taking(decision)(ResolverDecision.Basis.Filled, fill.line, film = Some(id), rule = rule))
      .orElse(fill.imdb.map(id => taking(decision)(ResolverDecision.Basis.Filled, fill.line, rule = rule,
        fallback = Some(ResolverDecision.Fallback(VoterFamily.Imdb.database, id, 1.0)))))
  }

  /** A cluster the families agreed on no film for, as its fill reads it: the cluster's `listings`, the families' known
   *  `verdicts`, the listings as their pages `stated` them, the year it reads a release as current by and the `families`
   *  in their order. */
  final case class Unfilled(listings: Seq[Listing], verdicts: Seq[FamilyVerdict], stated: Seq[Listing], thisYear: Int,
                            families: Seq[VoterFamily])
  /** A fill decided over what a verdict holds ([[FillTake.filled]]). */
  type Decide = (HeldAnswers, Unfilled) => Noted[Answer[Option[StoredFill]]]
}
