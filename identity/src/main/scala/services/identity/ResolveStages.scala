package services.identity

import services.identity.measures.Listing
import services.identity.vocabulary.{PinConstraints, TitleDecorations}
import services.titles.TitleForms

import IdentityResolver.Mutation

/** Stage A of a resolve — candidate generation, scoring and families — wired once, for the resolve
 *  and for [[NodeCandidates.of]]. */
private[identity] final class ResolveStages(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: TitleForms,
                                         calibration: IdentityCalibration, mutation: Mutation, pins: PinConstraints, decorations: TitleDecorations,
                                         corpus: Option[CorpusContext], ablated: Set[String]) {
  /** Every rule on: every resolve but an ablation run's. */
  def this(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: TitleForms, calibration: IdentityCalibration,
           mutation: Mutation, pins: PinConstraints, decorations: TitleDecorations, corpus: Option[CorpusContext] = None) =
    this(listings, lookups, normalizer, calibration, mutation, pins, decorations, corpus, Set.empty)

  /** The rules this resolve switches off (`ablated`, a rule ablation run's), as its acceptance and edges read them. */
  val ablation: RuleAblation = RuleAblation(ablated)

  private val arrival = mutation == Mutation.FirstWins
  // One listing per key, the smallest by the total order — never the first to arrive.
  private val all     = listings.toSeq.sorted.distinctBy(_.key)
  val ordered: Seq[Listing] = if (arrival) listings.toSeq.distinctBy(_.sortKey).filter(all.toSet) else all
  val generation = CandidateGeneration.gathered(ordered, lookups, normalizer, pins, decorations, corpus)
  val acceptance = new Acceptance(calibration, ablation)
  val scoring    = new CandidateScoring(generation, calibration, acceptance.weights, pins)
  val links      = new TitleLinks(normalizer, pins, generation.context.wholeTitle, generation.context.bannerSegment)
  val families   = new Families(scoring, acceptance, links, normalizer, if (mutation == Mutation.NarrowFamilies) Families.Blocking.TitleOnly else Families.Blocking.ByLinks)
}
