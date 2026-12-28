package services.identity

import services.identity.measures.Listing
import services.identity.vocabulary.{PinConstraints, TitleDecorations}
import services.titles.TitleForms

import IdentityResolver.{Altered, Mutation}

/** Stage A of a resolve — candidate generation, scoring and families — wired once, for the resolve
 *  and for [[NodeCandidates.of]]. */
private[identity] final class ResolveStages(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: TitleForms,
                                         inputs: ResolveInputs, corpus: Option[CorpusContext] = None, altered: Altered = Altered.Nothing) {
  import altered.mutation
  import inputs.{calibration, decorations, pins}

  /** The rules this resolve switches off (an ablation run's), as its acceptance and edges read them. */
  val ablation: RuleAblation = RuleAblation(altered.ablated)

  private val arrival = mutation == Mutation.FirstWins
  // One listing per key, the smallest by the total order — never the first to arrive.
  private val all     = listings.toSeq.sorted.distinctBy(_.key)
  val ordered: Seq[Listing] = if arrival then listings.toSeq.distinctBy(_.sortKey).filter(all.toSet) else all
  val generation = CandidateGeneration.gathered(ordered, lookups, normalizer, pins, decorations, corpus)
  val acceptance = new Acceptance(calibration, ablation)
  val scoring    = new CandidateScoring(generation, calibration, ListingDenials.of(generation.context.houses, acceptance), pins)
  val links      = new TitleLinks(normalizer, pins, generation.context.wholeTitle, generation.context.bannerSegment)
  val families   = new Families(scoring, acceptance, links, normalizer, if mutation == Mutation.NarrowFamilies then Families.Blocking.TitleOnly else Families.Blocking.ByLinks)
}

private[identity] object ResolveStages {
  /** Stage A of a shipped resolve over a report's own `calibration`, `pins` and `decorations`. */
  def over(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: TitleForms, calibration: IdentityCalibration,
           pins: PinConstraints, decorations: TitleDecorations): ResolveStages =
    new ResolveStages(listings, lookups, normalizer, ResolveInputs(pins, calibration, decorations))
}
