package services.identity

import models.TmdbId
import services.identity.measures.{IdentityMeasures, Listing, ResolverDecision, StageRelays}
import services.titles.TitleForms

/** A node's candidates as its family scored them, and its banners with the houses they are read as: what a report reading
 *  why a listing took what it took prints of a focused node ([[NodeCandidates.of]]). */
final case class NodeCandidates(label: String, candidates: Seq[NodeCandidates.CandidateScore], banners: Seq[String])

object NodeCandidates {

  /** One candidate as a node's family scored it, for a report reading why a listing took what it took. */
  final case class CandidateScore(tmdbId: TmdbId, title: String, year: Option[Int], probability: Double, searchRank: Option[Int],
                                  denial: Option[String],
                                  /** Whose stage production the record names as the listing's: its `season`'s, its `house`'s. */
                                  productionOf: Seq[String], explanation: String,
                                  untaken: Option[String] = None,
                                  /** The namesake the release veto denied it beside ([[ReleaseVeto]]). */
                                  releasedBeside: Option[TmdbId] = None) {
    def denied: Boolean = denial.isDefined
    def render: String =
      f"$tmdbId%8d ${ResolverDecision.percent(probability)}%6s rank ${searchRank.fold("-")(_.toString)}%2s" +
        s"${denial.fold("")(why => s" DENIED ($why)")}${untaken.fold("")(why => s" UNTAKEN ($why)")}${productionOf.map(" " + _).mkString} " +
        s"'$title'${year.fold("")(filmYear => s" ($filmYear)")} — $explanation"
  }
  object CandidateScore {
    private[identity] def of(scored: services.identity.measures.Scored, calibration: IdentityCalibration): CandidateScore =
      CandidateScore(scored.candidate.tmdbId, scored.candidate.film.title, scored.candidate.film.year, scored.probability, scored.rank,
        scored.denial.map(_.why), Option.when(scored.seasonProduction)("season").toSeq ++ Option.when(scored.houseProduction)("house"), calibration.explain(IdentityMeasures.ListingFilm, scored.measures),
        scored.untaken, scored.denial.flatMap(_.releasedBeside))
  }

  /** Every node holding a listing `focused` selects -- the resolve's own candidate pipeline, so the report shows what the
   *  resolve read: its candidates as its family scores them (best first), and each banner its candidates bill it under
   *  with the houses contending for that banner, best first, and the one learned. */
  def of(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: TitleForms,
         inputs: ResolveInputs)(focused: Listing => Boolean): Seq[NodeCandidates] = {
    val stages = new ResolveStages(listings, lookups, normalizer, inputs)
    import stages.scoring.{houseRanking, houses}
    IdentityResolver.focusedScored(stages)(focused).map { case (node, scored) =>
      val banners = scored.flatMap(candidate => StageRelays.billing(node.evidence.measured, candidate.candidate.film)).map(_.listingHouse).distinct.sorted
      NodeCandidates(node.label, scored.map(CandidateScore.of(_, inputs.calibration)),
        banners.map(banner => s"banner '$banner' → ${houses.of.getOrElse(banner, "no house")}; contenders: " +
          houseRanking.getOrElse(banner, Nil).take(4).map(_.render).mkString(", ")))
    }
  }
}
