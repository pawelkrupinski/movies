package services.identity

import scala.util.Random
import scala.util.hashing.MurmurHash3

import models.{ListingKey, TmdbId}
import services.identity.measures.{BannerHouses, Candidate, Evidence, EvidenceNode, Listing, MeasuredListing, Resolution, ResolverDecision, TakeOutcome}
import services.identity.vocabulary.{CandidateQuery, NodeId}
import services.titles.TitleForms

/**
 * THE POPULATION PROPERTY (docs/investigations/2026-11-01-flip-unification.md, stage 1): as a title's listings only
 * ARRIVE, with every answer filed, no listing's decided take goes back to a value it left (A -> B -> A). The 10-30 plan's
 * P2 ("as inputs only move from Pending to Known, a take only refines") holds for answers by the typed awaits; nothing
 * held it for the population. Addams, Keswick, Prima Facie and Torrington flipped while listings only arrived.
 *
 * A population is walked along sampled ARRIVAL CHAINS: an order of its listings cut into nested prefixes (at most `steps`
 * of them), each prefix resolved whole. A take read while it is Pending is no take (P1). It is a measure, not a rule:
 * nothing here moves a take.
 *
 *  - [[flips]]: one population, its resolve handed in (a spec's corpus, a slice);
 *  - [[report]]: every multi-listing family of a whole corpus, each resolved alone against the corpus's context (A3) with
 *    the family's absent listings taken out of it ([[Without]]): one family's population varies, the rest stay fixed.
 */
object PopulationMonotonicity {

  /** A take as the property reads it: the film (`tmdb:<id>`, a fallback's id, or `none`), or `None` while Pending. */
  def takeOf(decision: ResolverDecision): Option[String] = decision.outcome match {
    case TakeOutcome.Pending(_)  => None
    case TakeOutcome.Taken(film) => Some(film)
    case TakeOutcome.NoFilm(_)   => Some(TakeFlips.NoFilm)
  }

  /** `count` arrival chains of `listings`: each a seeded order cut into at most `steps` nested prefixes, the last whole. */
  def chains(listings: Seq[Listing], seed: Long, count: Int, steps: Int): Seq[Seq[Seq[Listing]]] = {
    val sorted = listings.sorted.distinctBy(_.key)
    (0 until count).map { c =>
      val order = new Random(seed * 31 + c).shuffle(sorted)
      val size  = math.max(1, math.ceil(order.size.toDouble / math.max(1, steps)).toInt)
      ((size until order.size by size).map(order.take) :+ order).distinctBy(_.size)
    }
  }

  /** Does a take sequence go back to a value it left? Pending steps (`None`) are skipped; repeats collapse. */
  def returns(takes: Seq[Option[String]]): Boolean = {
    val decided = TakeFlips.withoutRepeats(takes.flatten)
    decided.indices.exists(i => decided.indexOf(decided(i)) < i)
  }

  /** A listing whose take went back to a value it left along arrival chain `chain`: (prefix size, take) at each step. */
  final case class Flip(key: ListingKey, chain: Int, takes: Seq[(Int, Option[String])]) {
    /** The decided takes, each with the prefix size it was first taken at. */
    def path: String = takes.collect { case (n, Some(take)) => (n, take) }
      .foldLeft(Vector.empty[(Int, String)])((seen, step) => if seen.lastOption.exists(_._2 == step._2) then seen else seen :+ step)
      .map { case (n, take) => s"$take@$n" }.mkString(" -> ")
    /** Its shape: between two films, or a film dropped to none and given back, or none taken a film and dropped again. */
    def shape: String = {
      val decided = TakeFlips.withoutRepeats(takes.flatMap(_._2))
      val back    = decided.indices.find(i => decided.indexOf(decided(i)) < i).map(decided)
      if back.contains(TakeFlips.NoFilm) then "none-film-none"
      else if decided.contains(TakeFlips.NoFilm) then "film-none-film"
      else "film-film-film"
    }
  }

  /** The flips of one population along `count` chains, `resolve` a whole resolve of a subset, its takes by key. */
  def flips(listings: Seq[Listing], resolve: Seq[Listing] => Map[ListingKey, Option[String]], seed: Long, count: Int, steps: Int): Seq[Flip] =
    chains(listings, seed, count, steps).zipWithIndex.flatMap { case (chain, c) =>
      val takes = chain.map(prefix => prefix.size -> resolve(prefix))
      listings.map(_.key).distinct.flatMap { key =>
        val sequence = takes.flatMap { case (n, taken) => taken.get(key).map(n -> _) }
        Option.when(returns(sequence.map(_._2)))(Flip(key, c, sequence))
      }
    }

  // ── the exhaustive lattice ─────────────────────────────────────────────────────────────────

  /** A population small enough to walk EXHAUSTIVELY (every subset of its listings, [[latticeFlip]]): at most this many
   *  listings, 2^7 = 128 subsets. 72% of the corpus's multi-listing families (FAMILY-REPLAY 2026-11-04). */
  val ExhaustiveMax = 7

  /** Every subset of `n` listings, as bit masks, smallest first (the empty one too). */
  def subsets(n: Int): Seq[Int] = {
    require(n <= 20, s"$n listings: too many to walk every subset")
    (0 until (1 << n)).sortBy(m => (Integer.bitCount(m), m))
  }

  /**
   * An ARRIVAL flip over a population's whole LATTICE: since incremental == whole, the state after any arrival order is
   * the whole resolve of the listings present, so the lattice holds every order's states at once. Listing `own` (its
   * index among the `n`) flips when S1 < S2 < S3, each holding it, take decided at each, take(S1) == take(S3) !=
   * take(S2): exactly "some arrival order goes A -> B -> A". `takes(mask)`: the subset's take of the listing (None:
   * Pending, or not decided). The witness: (mask, take) of S1, S2, S3, the first in (size, mask) order -- deterministic.
   */
  def latticeFlip(n: Int, own: Int, takes: Int => Option[String]): Option[Seq[(Int, String)]] = {
    val vals = subsets(n).filter(m => (m & (1 << own)) != 0).flatMap(m => takes(m).map(m -> _))
    def within(a: Int, b: Int) = a != b && (a & ~b) == 0
    val flips = for
      (m2, b) <- vals.iterator
      (m1, a) <- vals.iterator if a != b && within(m1, m2)
      (m3, _) <- vals.find { case (m3, c) => c == a && within(m2, m3) }
    yield Seq(m1 -> a, m2 -> b, m3 -> a)
    flips.nextOption()
  }

  /** A corpus's context, built once, for resolving a family's SUBSETS: `present` of `family`'s listings resolved alone
   *  against it with the family's absent listings taken out ([[Without]]), the rest of the corpus fixed -- what the
   *  report's walk resolves, and the population walk's model under both its takes (a resolve of a few listings, not of
   *  the corpus beside them). */
  final class Subsets(val generation: CandidateGeneration, lookups: IdentityLookups, normalizer: TitleForms, inputs: ResolveInputs) {
    private val without = new Without.Index(generation)
    def resolve(family: Set[ListingKey], present: Seq[Listing]): Resolution =
      IdentityResolver.resolveWith(present, lookups, normalizer, inputs.calibration, IdentityResolver.Mutation.None, inputs.pins,
        inputs.decorations, Some(without(generation.context, family -- present.map(_.key))))
  }
  object Subsets {
    /** The context of `listings` (one per key, sorted), their answers gathered through `lookups` here -- the asking this
     *  factory's, never the constructor's (CLAUDE.md, "No IO at construction"). */
    def of(listings: Seq[Listing], lookups: IdentityLookups, normalizer: TitleForms, inputs: ResolveInputs): Subsets =
      new Subsets(CandidateGeneration.gathered(listings.sorted.distinctBy(_.key), lookups, normalizer, inputs.pins, inputs.decorations),
        lookups, normalizer, inputs)
  }

  /** A whole resolve of `listings` (no corpus beyond them), every listing's take as [[takeOf]] reads it. */
  def wholeTakes(lookups: IdentityLookups, normalizer: TitleForms, inputs: ResolveInputs)(listings: Seq[Listing]): Map[ListingKey, Option[String]] = {
    val r = IdentityResolver.resolve(listings, lookups, normalizer, inputs)
    listings.flatMap(l => r.decisionOf.get(l.key).map(d => l.key -> takeOf(d))).toMap
  }

  // ── the corpus report ──────────────────────────────────────────────────────────────────────

  /** One family's flips: its smallest listing's title, how many listings it holds, its flips and which of them are of a
   *  BARE listing (one publishing no fact of its own). */
  final case class FamilyFlips(title: String, listings: Int, flips: Seq[Flip], bare: Set[ListingKey])
  object FamilyFlips {
    /** The flips `found` of the family `members`, `lead` its first listing, `nodeOf` naming each member's node: none
     *  when none was found. */
    def of(lead: Listing, members: Seq[Listing], found: Seq[Flip], nodeOf: Map[ListingKey, EvidenceNode]): Option[FamilyFlips] =
      Option.when(found.nonEmpty)(FamilyFlips(lead.rawTitle, members.size, found,
        members.map(_.key).toSet.filter(key => nodeOf.get(key).exists(!_.evidence.measured.publishesAFact))))
  }

  /** A corpus's report: the multi-listing families, how many were walked (the rest past `maxFamily` or the time budget),
   *  the families that flipped, how many listings' whole-family take differed from the corpus resolve's (A3: 0 expected),
   *  and the CONTESTED bare listings of the corpus resolve ([[Resolution.contested]]), each with its take there. */
  final case class Report(families: Int, walked: Int, tooLarge: Int, outOfTime: Int, seconds: Double, flipped: Seq[FamilyFlips],
                          apart: Int, contested: Seq[(ListingKey, Option[String], Map[TmdbId, Set[String]])]) {
    def flips: Seq[(FamilyFlips, Flip)] = flipped.flatMap(f => f.flips.map(f -> _))
    def listingsFlipped: Int = flipped.map(_.flips.map(_.key).distinct.size).sum
    def bareFlipped: Int     = flipped.map(f => f.flips.map(_.key).distinct.count(f.bare)).sum
    def byShape: Map[String, Int] = flips.map(_._2).groupBy(_.key).values.flatMap(_.headOption.map(_.shape)).groupMapReduce(identity)(_ => 1)(_ + _)
    /** The contested bare listings taking a film now: what stage 5 would move to none. */
    def contestedTaking: Int = contested.count(_._2.exists(_ != TakeFlips.NoFilm))
    def line(country: String): String =
      f"kind=identity.population_flips country=$country families=$families walked=$walked too_large=$tooLarge out_of_time=$outOfTime " +
        f"families_flipped=${flipped.size} listings_flipped=$listingsFlipped bare_flipped=$bareFlipped " +
        byShape.toSeq.sorted.map { case (shape, n) => s"shape_$shape=$n" }.mkString(" ") +
        f" a3_apart=$apart contested_bare=${contested.size} contested_bare_taking=$contestedTaking seconds=$seconds%.0f"
  }

  /** How far a report walks: `count` arrival chains a family, until `budgetSeconds` is spent, on `threads` threads, each
   *  family of at most `maxFamily` listings (a bigger one is counted as too large). */
  final case class WalkBounds(count: Int = 4, budgetSeconds: Double = 900, threads: Int = 1, maxFamily: Int = 300)

  /** The most steps an arrival chain is cut into. */
  private val Steps = 6

  /** Every family of `whole` (the corpus resolve of `listings`) holding two listings or more, at most `maxFamily`, walked
   *  along `count` arrival chains of at most `Steps` steps, smallest family id first, until `budgetSeconds` is spent on
   *  `stopwatch` (the caller's: a tool's composition root hands down its own). On `threads` threads: each family's walk
   *  reads the corpus's context and answers and writes nothing they hold (its resolves build their own generation and
   *  scope), so families walk side by side and their findings are gathered in family order -- the same report as one
   *  thread's while the budget is not spent (a family starts, on any thread, only while it is not). */
  def report(listings: Seq[Listing], lookups: IdentityLookups, normalizer: TitleForms, inputs: ResolveInputs, whole: Resolution,
             stopwatch: tools.Stopwatch, bounds: WalkBounds = WalkBounds()): Report = {
    import bounds.*
    val started    = stopwatch.start()
    val all        = listings.sorted.distinctBy(_.key)
    val subsets    = Subsets.of(all, lookups, normalizer, inputs)
    val nodeOf     = subsets.generation.nodeOfListing
    val families   = multiListingFamilies(all, whole.familyOf, _ => true)
    val (fits, large) = families.partition(_._2.sizeIs <= maxFamily)
    // a family is walked only when it starts inside the budget; none when it does not
    def walkedInTime(lead: Listing, members: Seq[Listing]): Option[(Option[FamilyFlips], Int)] =
      Option.when(started.seconds < budgetSeconds)(new FamilyWalk(lead, members, subsets, whole).walked(nodeOf, count, Steps))
    // a family holds two listings or more (multiListingFamilies): it has a lead
    val walks     = Regions.inOrder(fits, threads) { case (_, members) => members.headOption.flatMap(walkedInTime(_, members)) }
    val walked    = walks.count(_.isDefined)
    val apart     = walks.flatten.map(_._2).sum
    val flipped   = walks.flatten.flatMap(_._1)
    val contested = whole.contested.toSeq.sortBy(_._1)(using ListingKey.ordering).map { case (key, backed) =>
      (key, whole.decisionOf.get(key).flatMap(takeOf), backed) }
    Report(families.size, walked, large.size, fits.size - walked, started.seconds, flipped, apart, contested)
  }

  /** The families of `familyOf` holding two of `listings` or more, one of them `focus`ed, smallest family id first. */
  private[identity] def multiListingFamilies(listings: Seq[Listing], familyOf: Map[ListingKey, Int], focus: ListingKey => Boolean): Seq[(Int, Seq[Listing])] =
    listings.groupBy(l => familyOf.getOrElse(l.key, -1)).toSeq.filter { case (id, ls) => id >= 0 && ls.sizeIs >= 2 && ls.exists(l => focus(l.key)) }.sortBy(_._1)

  /** One family walked, `lead` its first listing: its flips, if any, and how many of its listings' whole-family take
   *  differed from the corpus's. */
  private final class FamilyWalk(lead: Listing, members: Seq[Listing], subsets: Subsets, whole: Resolution) {
    private val keys  = members.map(_.key).toSet

    private def resolve(prefix: Seq[Listing]): Map[ListingKey, Option[String]] = {
      val r = subsets.resolve(keys, prefix)
      prefix.flatMap(l => r.decisionOf.get(l.key).map(d => l.key -> takeOf(d))).toMap
    }

    def walked(nodeOf: Map[ListingKey, EvidenceNode], count: Int, steps: Int): (Option[FamilyFlips], Int) = {
      val seed   = MurmurHash3.stringHash(lead.sortKey).toLong
      val found  = flips(members, resolve, seed, count, steps)
      val alone  = resolve(members)
      val apart  = members.count(l => whole.decisionOf.get(l.key).map(takeOf) != alone.get(l.key))
      (FamilyFlips.of(lead, members, found, nodeOf), apart)
    }
  }

  /**
   * The corpus's context with some listings ABSENT: their title-group entries ([[CorpusContext.titleGroup]], what a film's
   * backing reads) and their nodes' reached candidates ([[CorpusContext.reachedBy]]) gone, a node that keeps a present
   * listing named by its smallest present one, as a resolve of the present listings names it. The corpus's learned
   * facts (venue titles, houses, whole titles and pieces) stay as the whole corpus learned them: a family's own few
   * listings move them rarely, and the report says it reads them so.
   */
  object Without {
    /** The corpus's nodes, indexed for [[Without]]: each title key's entries by listing, and each listing's node. */
    final class Index(generation: CandidateGeneration) {
      private[PopulationMonotonicity] val groups: Map[String, Seq[(ListingKey, (String, MeasuredListing))]] =
        generation.nodes.flatMap(node => node.listings.map(l => CorpusContext.titleOf(node) -> (l.key, Backer.of(l) -> node.evidence.measured))).groupMap(_._1)(_._2)
      private[PopulationMonotonicity] val nodeOf: Map[ListingKey, EvidenceNode] = generation.nodeOfListing
      def apply(context: CorpusContext, absent: Set[ListingKey]): CorpusContext =
        if absent.isEmpty then context else new Without(context, absent, this)
    }
  }

  private final class Without(context: CorpusContext, absent: Set[ListingKey], index: Without.Index) extends CorpusContext {
    private val touched: Map[NodeId, EvidenceNode] = absent.flatMap(index.nodeOf.get).map(node => node.id -> node).toMap
    // a touched node's present name: its smallest present listing's sort key, none when every listing is absent
    private def renamed(id: NodeId): Option[NodeId] = touched.get(id).fold(Option(id))(node =>
      node.listings.filterNot(l => absent(l.key)).map(_.sortKey).minOption.map(NodeId(_)))
    def candidate(id: TmdbId): Option[Candidate] = context.candidate(id)
    def houses: BannerHouses = context.houses
    def houseRanking: Map[String, Seq[BannerHouses.Contender]] = context.houseRanking
    // the index's groups are the corpus's own (CorpusContext.gathered's titleGroups, over the same nodes), absent ones out
    def titleGroup(key: String): Seq[(String, MeasuredListing)] =
      index.groups.getOrElse(key, Nil).collect { case (k, entry) if !absent(k) => entry }
    def wholeTitle(sanitised: String): Boolean = context.wholeTitle(sanitised)
    def segmentSpread(sanitised: String): Int = context.segmentSpread(sanitised)
    def reachedBy(key: String): Seq[(NodeId, Set[TmdbId])] =
      context.reachedBy(key).flatMap { case (id, reached) => renamed(id).map(_ -> reached) }
    def ranked(query: CandidateQuery): Option[Seq[TmdbId]] = context.ranked(query)
    override def evidenceOf(listing: Listing): Option[Evidence] = context.evidenceOf(listing)
  }
}
