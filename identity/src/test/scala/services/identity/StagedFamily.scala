package services.identity

import services.identity.FilmTable.F
import services.identity.measures.{EvidenceNode, Listing}
import services.identity.vocabulary.{Pin, PinConstraints, TitleDecorations}
import services.movies.SingleCountryNormalizer
import services.titles.TitleNormalizer

/** The resolve's stages over `listings` and a film table of `records` (numbered by TMDB's ids or not: `tmdbNumbered`, the
 *  agreement's `FamilyLookups`), and the group voting over them: what a spec reads a family's scope, scores and votes off. */
private[identity] final class StagedFamily(listings: Seq[Listing], records: Seq[F], tmdbNumbered: Boolean = true,
                                           calibration: IdentityCalibration = IdentityCalibration.resolver, pins: Seq[Pin] = Nil,
                                           normalizer: TitleNormalizer = SingleCountryNormalizer.titleNormalizer) {
  val stages = new ResolveStages(listings, new FilmTable(records, normalizer, tmdbNumbered), normalizer,
    ResolveInputs(PinConstraints(pins), calibration, TitleDecorations.None))
  val voting = new ClusterVoting(stages.scoring, stages.families, stages.acceptance)
  def node(l: Listing): EvidenceNode = stages.generation.nodes.find(_.listings.exists(_.key == l.key)).get
}
