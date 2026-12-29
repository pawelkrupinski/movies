package services.identity

import scala.collection.mutable

import models.ListingKey
import services.identity.measures.{Listing, Resolution, ResolverDecision}
import services.identity.vocabulary.MultiMaps.*
import services.identity.vocabulary.{AnswersChanged, CandidateQuery, PinConstraints, Question, TitleDecorations}
import services.titles.TitleNormalizer

/**
 * The identity model kept current EVENT BY EVENT — listings a scrape saw, listings it no longer
 * sees, answers the fill filed — instead of re-resolved from scratch on a schedule. Its contract
 * is [[IdentityResolver.resolve]]'s: after every event, its [[decisions]] are what a resolve of the
 * listings it holds would decide over `lookups` as they are then (P1: a resolve is a function of
 * the set, so the order events arrive in is not an input).
 *
 * It keeps the model FAMILY BY FAMILY and re-resolves only the families an event can move (A3: a
 * family decides alone, against the corpus's [[CorpusContext]], as the whole resolve does):
 *
 *  - a family whose listings changed, or whose questions or records gained an answer;
 *  - a family whose slice of the corpus context changed value ([[CorpusContext.Reads]]);
 *  - and every family those, re-resolved, now share a block key with — a match or a title that
 *    merges them — until no re-resolved family shares a key with one left alone.
 */
final class IncrementalResolver(lookups: IdentityLookups, normalizer: TitleNormalizer, calibration: IdentityCalibration,
                                pins: PinConstraints = PinConstraints.None,
                                decorations: TitleDecorations = TitleDecorations.resolver,
                                store: IdentityModelStore,
                                rules: String = "",
                                regionBatch: Int = IncrementalResolver.RegionBatch,
                                mutation: IncrementalResolver.Mutation = IncrementalResolver.Mutation.None,
                                traces: IdentityTraceSink = IdentityTraceSink.Discard,
                                regionThreads: Int = 1,
                                takeUpThreads: Int = 1) {
  import IdentityResolver.RegionFamily
  import IncrementalResolver.Mutation

  // A family keeps the DIGEST of the corpus facts it read, not the facts: comparing digests tells
  // whether it still reads the same, and it holds no copy of another family's records.
  private final case class Family(resolved: RegionFamily, digest: Long) {
    val storeId: StoredFamilyId = StoredFamily.idOf(resolved.listings)
    lazy val nodes: Int = resolved.nodeKeys.values.toSet.size
  }

  // What the model knows per listing key — the listing it holds (null once released) and the family
  // it is in (-1 for none) — in ONE entry: two maps over the same keys kept a hash node each per
  // listing and boxed every family id (~12 MB on worker-us). A key goes when both are gone: a released
  // listing's family still claims it until that family is forgotten.
  private val byKey         = mutable.HashMap.empty[ListingKey, IncrementalResolver.Keyed]
  private val atVenue       = mutable.HashMap.empty[String, Set[ListingKey]]
  private val corpus        = new LiveCorpus(normalizer, pins, decorations)
  private val families      = mutable.HashMap.empty[Int, Family]
  private val readersOf     = mutable.HashMap.empty[String, Set[Int]]
  // Which families asked each question and read each record: what an answer event re-resolves.
  private val askersOf      = mutable.HashMap.empty[CandidateQuery, Set[Int]]
  private val filmReadersOf = LiveCorpus.FilmMap.empty[Set[Int]]
  private val familiesOfKey = mutable.HashMap.empty[String, Set[Int]]
  // Family ids number the LIVE families: a freed id is taken again, smallest first, so ids stay
  // below the family count and inside the worker's raised small-integer cache
  // (`-XX:AutoBoxCacheMax`, infra/jvm/worker.options) — boxed in five maps and sets, a counter that
  // only grew made each box a fresh Integer (~10 MB on worker-us). Smallest-first keeps the ids a
  // pure function of the event sequence.
  private val freedIds      = mutable.BitSet.empty
  private var nextFamily    = 0
  private var reResolved    = 0
  private val clock         = new IncrementalResolver.Timings

  /** The listings the model holds at `venue`: what a venue's next scrape is diffed against. */
  def heldAt(venue: String): Set[ListingKey] = atVenue.getOrElse(venue, Set.empty)
  /** Every listing the model holds. */
  // An array, not a list: every projection reads it (~100k on worker-us), and a cell per listing was ~2.4 MB a projection.
  def listings: Seq[Listing] = byKey.valuesIterator.flatMap(k => Option(k.listing)).to(scala.collection.immutable.ArraySeq)

  /** Several events at once — listings scraped (a venue's, or a whole corpus at boot), listings gone and answers that
   *  landed together — resolving a family they all touch once, not once per event, a bounded batch at a time. */
  def batch(seen: Seq[Listing] = Nil, gone: Seq[ListingKey] = Nil, answered: AnswersChanged = AnswersChanged.Empty): Unit =
    // One batch, one version of every answer: the context's refresh and every region resolved in it read them through
    // one `BatchAnswers` (docs/design/resolver-answer-snapshot.md, stage 2); an answer filed meanwhile is the next
    // batch's event.
    lookups.inBatch(batchLookups => drained(seen, gone, answered, new BatchAnswers(batchLookups)))

  private def drained(seen: Seq[Listing], gone: Seq[ListingKey], answered: AnswersChanged, answers: IdentityLookups): Unit = {
    val left    = gone.filter(isHeld)
    // two listings under one key in a batch: the one a whole resolve keeps, the smallest by the total order
    // ([[Listing.distinct]]) — never the last to arrive
    val arriving = IncrementalResolver.onePerKey(seen)
    left.foreach(release)
    // A listing whose detail page was answered anew is seen again: its evidence may have moved —
    // also when its venue re-published it unchanged in the same batch, which alone would not.
    // (A listing that left in this batch is released already, so it is held no more.)
    val redetailed = answered.details.flatMap(heldListing)
    val fresh      = arriving.filterNot(listing => heldListing(listing.key).contains(listing))
    // An equal listing re-published with another poster, other screening days or names resolves nothing again, but is
    // held in its place, under the held key object its families name: the stages after the model read those fields
    // off the model's listings (`listings`, which the projection's own listings adopt).
    arriving.foreach(listing => byKey.get(listing.key).foreach { keyed =>
      val held = keyed.listing
      if held ne null then Listing.republishedAs(held, listing).foreach(keyed.listing = _)
    })
    val freshKeys  = fresh.iterator.map(_.key).toSet
    val arrived    = fresh ++ redetailed.filterNot(listing => freshKeys(listing.key))
    arrived.foreach(hold)
    val moved   = clock.context(corpus.gone(left, answers) ++ corpus.seen(arrived, answers) ++ corpus.answered(answered, answers))
    val asked   = answered.queries.flatMap(askersOf.getOrElse(_, Set.empty)) ++ answered.films.flatMap(filmReadersOf.getOrElse(_, Set.empty))
    update((left ++ arrived.map(_.key)).flatMap(familyOf).toSet ++ asked, arrived.map(_.key).toSet, moved, answers)
  }

  /** Take up the model `store` kept, over the listings held now: every stored family whose listings
   *  are all still held and still the same nodes, claimed by no other stored family, and whose
   *  corpus facts read the same (its slice's digest) stands as it was; every other listing — one
   *  whose family changed while the model was not running, or that no stored family holds — is
   *  resolved anew, a title-key component at a time. What moved while it was down is exactly what
   *  those checks find, so a restart needs no replay of what it missed. Its regions are resolved `takeUpThreads` side by
   *  side: a take-up is the worker's boot, and every listing no family stands for is resolved in it.
   *
   *  Families decided under another rules version stand for nothing. Under the same version but other title rules -- the
   *  country's, which the version leaves out ([[TitleRuleRecord]]) -- a family stands only when it also reads the title
   *  rules as it read them ([[TitleRuleChange]]): a title-rule change re-resolves the families that read what it moved. */
  def restore(taken: Seq[Listing]): Unit = lookups.inBatch { batchLookups =>
    val listings = IncrementalResolver.onePerKey(taken)
    // A take-up is one batch: one version of every answer it reads (as [[batch]]).
    val answers  = new BatchAnswers(batchLookups)
    listings.foreach(hold)
    clock.context(corpus.seen(listings, answers)): Unit // a restore re-resolves from the stored families: what changed is not asked
    val since = titleRulesSince
    val (stored, outruled) = since.fold((Seq.empty[StoredFamily], store.families().map(_.id).toSet))(_ => (store.families(), Set.empty[StoredFamilyId]))
    val titles = since.flatten
    // The keys two stored families claim, found in one pass — not by grouping every stored key.
    val claimed = { val once = mutable.HashSet.empty[ListingKey]
                    stored.iterator.flatMap(_.family.listings).filterNot(once.add).toSet }
    val (standing, fallen) = stored.partition(stands(_, claimed, titles))
    // A standing family's slice digests to what it stored — the check above just computed it — so it
    // is kept, not digested again (half a UK take-up's hashing when it was).
    standing.foreach(family => remember(family.family, family.digest))
    // Dropped only AFTER the re-resolve, and only where it decided no family under the same id: most
    // re-resolved families decide what they did before, and their stored family and traces are then
    // compared and kept rather than deleted and written again (all ~165k US traces, every boot after
    // a rules change, when they were dropped first). In a `finally`, so a failed resolve still drops them.
    val dropped = outruled ++ fallen.map(_.id)
    try update(Set.empty, unresolved, CorpusContext.Changed.None, answers, threads = takeUpThreads)
    finally {
      val gone = dropped -- families.valuesIterator.map(_.storeId)
      store.replace(gone, Nil)
      traces.settle(gone, Nil)
    }
    ruled()
  }

  /** How the country's title rules read against the store's, none where the store's families were decided under another rules version ([[TitleRuleChange.since]]). */
  private def titleRulesSince: Option[Option[TitleRuleChange]] =
    Option.when(store.rulesVersion.contains(rules))(TitleRuleChange.since(store.titleRules, titleRules, normalizer)).flatten

  /** The held listings no family holds. */
  private def unresolved: Set[ListingKey] = byKey.collect { case (key, k) if (k.listing ne null) && k.family < 0 => key }.toSet

  /** The country's title rules as the store records them, made once. */
  private lazy val titleRules: String = TitleRuleChange.record(normalizer)

  /** Does a stored family stand at a restore: its listings all held and claimed by no other, still the same nodes, its
   *  corpus facts reading the same (its slice's digest), and -- the title rules moved -- the title rules read alike? */
  private def stands(family: StoredFamily, claimed: Set[ListingKey], titles: Option[TitleRuleChange]): Boolean =
    family.family.listings.forall(key => isHeld(key) && !claimed(key)) &&
      family.family.nodeKeys.forall { case (key, node) => corpus.nodeKeyOf(key).contains(node) } &&
      (mutation == Mutation.TrustStored || clock.slices(corpus.slice(family.family.reads).digest) == family.digest) &&
      titles.forall(readsTitlesAlike(family, _))

  /** Does a stored family read the title rules as it read them, after they changed ([[TitleRuleChange]])? Its members as
   *  the model reads them, and every title it read through the title forms; a family stored before either was kept
   *  stands for nothing. */
  private def readsTitlesAlike(family: StoredFamily, change: TitleRuleChange): Boolean = {
    val members = family.family.listings.toSeq.flatMap(heldListing)
    (mutation == Mutation.IgnoreMembers || family.members.contains(TitleRuleChange.membersDigest(members))) &&
      (mutation == Mutation.IgnoreTitleForms || family.titles.exists(change.readsAlike(_, members)))
  }

  /** The model as a [[Resolution]] — what the projection reads: its decisions and the records of the films it decided.
   *  It carries no families (an empty `familyOf`: read [[familyOf]] on the model's thread) and counts no edges or
   *  lookups, which are a whole resolve's. Every projection reads one, and a map of every listing's family was a third
   *  of worker-us's model thread (2026-10-05) for a reader that never looked at it. */
  def resolution: Resolution = {
    val decided = decisions
    Resolution.ofModel(decided, corpus.nodeCount, corpus.films(decided.flatMap(_.film).distinct))
  }

  /** The questions and records the model's lookups do not know yet: what a fill should ask. */
  def gaps: AnswersChanged = corpus.gaps
  /** Is `question` one of [[gaps]]? A drain wakes it then even when its own ask filed the change
   *  ([[ObservationReads.changedBy]]). */
  def holdsOpen(question: Question): Boolean = corpus.holdsOpen(question)

  /** Every decision, in the whole resolve's order. */
  def decisions: Seq[ResolverDecision] = families.values.flatMap(_.resolved.decisions).toSeq.sortBy(_.firstMember)(using ListingKey.ordering)
  /** Each listing's family. */
  def familyOf: Map[ListingKey, Int] = byKey.collect { case (key, k) if k.family >= 0 => key -> k.family }.toMap
  /** What the family holding `key` read of the corpus's learned context ([[staleOf]] wakes it when that moves), with the
   *  slice of the context it reads now; `None` for a listing no family holds. A reader on the model's thread (`caughtUp`)
   *  tells by it a take moved because the corpus around a listing moved -- a sibling under its banner leaving -- from churn. */
  def contextSliceOf(key: ListingKey): Option[CorpusContext.Slice] = familyOf(key).map(id => corpus.slice(families(id).resolved.reads))
  /** Each family's candidate questions, with its decisions: what the fill picks aged questions from. */
  def familyQuestions: Seq[(Set[CandidateQuery], Seq[ResolverDecision])] =
    families.values.toSeq.map(f => (f.resolved.queries, f.resolved.decisions))

  /** Every listing key the families name — their listings, node maps and decisions' members — and each node text:
   *  what the one-object-per-listing checks read. */
  private[identity] def familyKeys: Iterator[ListingKey] = families.valuesIterator.flatMap(family =>
    family.resolved.listings.iterator ++ family.resolved.nodeKeys.keysIterator ++ family.resolved.decisions.iterator.flatMap(_.members))
  private[identity] def familyNodeTexts: Iterator[(ListingKey, String)] = families.valuesIterator.flatMap(_.resolved.nodeKeys)
  private[identity] def nodeTextOf(key: ListingKey): Option[String] = corpus.nodeKeyOf(key)

  /** How many families the model holds, and how many listings. */
  def familyCount: Int = families.size
  def heldCount: Int   = heldListings
  /** How large the model's families are: a family grown past a region resolves slowly every time
   *  anything in it moves, so its size is what a slow model shows first. */
  def sizes: IncrementalResolver.FamilySizes = {
    val largest = families.values.toSeq.sortBy(family => (-family.resolved.listings.size, family.storeId)).take(IncrementalResolver.Largest)
    IncrementalResolver.FamilySizes(
      largest.map { family =>
        val perNode = family.resolved.nodeKeys.values.groupMapReduce(identity)(_ => 1)(_ + _)
        IncrementalResolver.FamilySize(family.resolved.listings.size, family.nodes, family.resolved.blockKeys.size,
          perNode.toSeq.sortBy { case (node, count) => (-count, node) }.take(IncrementalResolver.Largest))
      },
      largestNodes = families.values.map(_.nodes).maxOption.getOrElse(0),
      large        = families.values.count(_.resolved.listings.size > regionBatch),
      regionBatch  = regionBatch)
  }
  /** How many families the model has re-resolved since it was made: the work its events cost. */
  def familiesResolved: Int = reResolved
  /** Where the model's time went since it was made: keeping the corpus context, resolving regions,
   *  and comparing families' context slices. */
  def timings: IncrementalResolver.Timings = clock

  private def update(touched: Set[Int], arrived: Set[ListingKey], moved: CorpusContext.Changed, answers: IdentityLookups,
                     threads: Int = regionThreads): Unit = {
    val context: CorpusContext = corpus
    val stale  = staleOf(moved, context)
    val rounds = new UpdateRounds(mutable.HashSet.empty[Int] ++ touched ++ stale, context, answers, threads)
    val loose  = arrived -- (touched ++ stale).flatMap(id => families(id).resolved.listings)
    // What is resolved together: each family whole, and the listings no family holds a title
    // component (or a batch's worth of one) at a time.
    rounds.resolve((touched ++ stale).toSeq.sorted.map(id => families(id).resolved.listings) ++
      clock.context(corpus.titleComponents(loose)).sortBy(_.size).flatMap(_.grouped(regionBatch)).map(_.toSet))
    settle(rounds.settled.values.toSeq, rounds.replaced, context, rounds.titlesOf)
  }

  /** A family reading none of the keys the event moved reads what it read before; one that does is stale only if the
   *  values it reads changed. */
  private def staleOf(moved: CorpusContext.Changed, context: CorpusContext): Set[Int] =
    if mutation == Mutation.IgnoreContext then Set.empty[Int]
    else clock.slices(moved.keys.flatMap(readersOf.getOrElse(_, Set.empty)).filter(id => context.slice(families(id).resolved.reads).digest != families(id).digest))

  /** One update's resolve: the units, packed into batches of at most `regionBatch` listings; a family a result now
   *  shares a block key with — one left alone, or one this update already settled — is pulled in and resolved again
   *  beside it, in the next round. Every other result is final. A region is so as large as the families it holds, never
   *  as every family an event touched. */
  private final class UpdateRounds(val replaced: mutable.HashSet[Int], context: CorpusContext, answers: IdentityLookups, threads: Int) {
    val settled = mutable.LinkedHashMap.empty[Set[ListingKey], RegionFamily]
    /** The titles each settled family's region read through the title forms: every family of a region is told all its
     *  region read, which holds what each read. */
    val titlesOf = mutable.HashMap.empty[Set[ListingKey], TitleFormInputs]
    // The settled families by block key: what a result looks its settled neighbours up in, not a scan
    // of every family settled so far (a seed settles them all, so the scan was quadratic in families).
    private val settledOfKey = mutable.HashMap.empty[String, mutable.Set[Set[ListingKey]]]

    def resolve(first: Seq[Set[ListingKey]]): Unit = {
      var units = first
      while units.nonEmpty do units = round(units)
    }

    /** One round: its regions, and the units the next round resolves again. A round's regions read the context, the
     *  lookups and the listings held, none of which the round's own results move (they are folded in below, in batch
     *  order): resolved side by side on `threads` (`regionThreads`, or a take-up's `takeUpThreads`), each region is what
     *  it would be resolved alone, and the fold is the same. */
    private def round(units: Seq[Set[ListingKey]]): Seq[Set[ListingKey]] = {
      val next = mutable.ArrayBuffer.empty[Set[ListingKey]]
      val regions = Regions.pack(units, regionBatch).map(batch => batch.toSeq.flatMap(heldListing)).filter(_.nonEmpty)
      val resolved = Regions.inOrder(regions, threads)(listings => TitleRuleChange.recorded(normalizer)(forms =>
        clock.resolves(listings.size)(answers.inResolve(resolving => IdentityResolver.resolveRegion(listings, resolving, forms, calibration, pins, decorations, context)))))
      resolved.foreach { case (result, titles) =>
        reResolved += result.size
        result.foreach(family => fold(family, titles).foreach(next += _))
      }
      next.toSeq
    }

    /** Settles `family`, or — sharing a block key with a family left alone or one settled already — the unit to resolve
     *  again with them. */
    private def fold(family: RegionFamily, titles: TitleFormInputs): Option[Set[ListingKey]] = {
      val joined = if mutation == Mutation.NoExpansion then Set.empty[Int]
                   else family.blockKeys.flatMap(key => familiesOfKey.getOrElse(key, Set.empty)) -- replaced
      val back   = if mutation == Mutation.NoExpansion then Seq.empty[RegionFamily]
                   else family.blockKeys.iterator.flatMap(settledOfKey.getOrElse(_, Nil)).distinct.flatMap(settled.get)
                     .filter(_.blockKeys.exists(family.blockKeys)).toSeq
      if joined.isEmpty && back.isEmpty then {
        settled(family.listings) = family
        titlesOf(family.listings) = titles
        family.blockKeys.foreach(key => settledOfKey.getOrElseUpdate(key, mutable.HashSet.empty) += family.listings)
        None
      } else {
        back.foreach { again =>
          settled.remove(again.listings): Unit
          titlesOf.remove(again.listings): Unit
          again.blockKeys.foreach(key => settledOfKey.get(key).foreach(_ -= again.listings))
        }
        replaced ++= joined
        Some(family.listings ++ joined.flatMap(id => families(id).resolved.listings) ++ back.flatMap(_.listings))
      }
    }
  }

  /** The families an update settled replace the ones it re-resolved. The rules behind each settled family's decisions go
   *  to the trace store — built there, off this thread, family by family, from the family as resolved and each of its
   *  listings' venue and title — and the model keeps the decisions with only what a stage after it reads of them
   *  ([[DecisionTrace.kept]]). One family's hand-over holds only its own: a store may drop it unbuilt, once a later
   *  update re-resolves the family. The canonical and search tiers are read once per cleaned title across the batch. */
  private def settle(settled: Seq[RegionFamily], replaced: mutable.HashSet[Int], context: CorpusContext,
                     titlesOf: collection.Map[Set[ListingKey], TitleFormInputs]): Unit = {
    val removed = replaced.flatMap(id => families.get(id).map(_.storeId)).toSet
    replaced.foreach(forget)
    // shared by the regions resolved side by side: a concurrent map, each cleaned title's tiers read once (or, raced, alike)
    val byClean = scala.collection.concurrent.TrieMap.empty[String, Seq[String]]
    val traced = settled.map { family =>
      val id     = StoredFamily.idOf(family.listings)
      val titled = family.listings.iterator.flatMap(key => heldListing(key).map(listing => key -> (listing.cinema, listing.rawTitle))).toMap
      SettledFamily(id, family, key =>
        titled.get(key).fold(Seq.empty[String]) { case (cinema, raw) =>
          normalizer.firedRules(cinema, raw, byClean) }, Some(calibration))
    }
    clock.slices(settled.foreach(family => remember(family.copy(decisions = family.decisions.map(_.withTraceKept)),
      context.slice(family.reads).digest)))
    val added   = settled.flatMap(family => family.listings.headOption.flatMap(first => familyOf(first)).flatMap(families.get).map { kept =>
      StoredFamily(kept.storeId, kept.resolved, kept.digest, titlesOf.get(family.listings),
        Some(TitleRuleChange.membersDigest(family.listings.toSeq.flatMap(heldListing))))
    })
    store.replace(removed -- added.map(_.id), added)
    traces.settle(removed, traced)
    ruled()
  }

  /** The store's families are this model's: record the rules they are decided under, once. */
  private var rulesRecorded = false
  private def ruled(): Unit = if !rulesRecorded then { store.recordRulesVersion(rules); store.recordTitleRules(titleRules); rulesRecorded = true }

  // A listing is filed under its OWN key object — the one its families, decisions and node maps are made to name
  // ([[remember]]), and the corpus files it under: a listing re-published with other fields comes with a new one,
  // and the model's maps would otherwise keep the old beside it.
  private def hold(listing: Listing): Unit = {
    val keyed = byKey.get(listing.key) match {
      case Some(was) if Option(was.listing).exists(_.key eq listing.key) => was
      case was                                                         =>
        byKey.remove(listing.key): Unit
        val entry = was.getOrElse(new IncrementalResolver.Keyed)
        byKey(listing.key) = entry
        entry
    }
    if keyed.listing eq null then heldListings += 1
    keyed.listing = listing
    atVenue.updateWith(listing.venue)(keys => Some(keys.getOrElse(Set.empty) - listing.key + listing.key)): Unit
  }
  private def release(key: ListingKey): Unit = heldListing(key).foreach { listing =>
    val keyed = byKey(key)
    keyed.listing = null; heldListings -= 1
    if keyed.family < 0 then { byKey.remove(key): Unit }
    atVenue.removeValue(listing.venue, key)
  }

  private var heldListings = 0
  private def isHeld(key: ListingKey): Boolean = byKey.get(key).exists(_.listing ne null)
  private def heldListing(key: ListingKey): Option[Listing] = byKey.get(key).flatMap(k => Option(k.listing))
  /** The listing the model holds under `key`, if it holds one: what an event replaces. */
  def held(key: ListingKey): Option[Listing] = heldListing(key)
  private def familyOf(key: ListingKey): Option[Int] = byKey.get(key).collect { case k if k.family >= 0 => k.family }

  private def forget(id: Int): Unit = families.remove(id).foreach { family =>
    freedIds += id
    family.resolved.listings.foreach(key => byKey.get(key).filter(_.family == id).foreach { keyed =>
      keyed.family = -1
      if keyed.listing eq null then { byKey.remove(key): Unit }
    })
    family.resolved.blockKeys.foreach(familiesOfKey.removeValue(_, id))
    family.resolved.reads.keys.foreach(readersOf.removeValue(_, id))
    family.resolved.queries.foreach(askersOf.removeValue(_, id))
    family.resolved.films.foreach(filmReadersOf.removeValue(_, id))
  }

  /** The held listing's own key object for `key` (`key` itself for a listing no longer held). */
  private def heldKey(key: ListingKey): ListingKey = heldListing(key).fold(key)(_.key)
  /** The corpus's object for a node's `text` when it is the node `key` is one of now. */
  private def heldText(key: ListingKey, text: String): String = corpus.nodeKeyOf(key).filter(_ == text).getOrElse(text)

  private def remember(family: RegionFamily, digest: Long): Unit = {
    val resolved = family.sharing(heldKey, heldText)
    val id = freedIds.headOption.fold { val fresh = nextFamily; nextFamily += 1; fresh } { free => freedIds -= free; free }
    families(id) = Family(resolved, digest)
    resolved.listings.foreach(key => byKey.getOrElseUpdate(key, new IncrementalResolver.Keyed).family = id)
    resolved.blockKeys.foreach(familiesOfKey.addValue(_, id))
    resolved.reads.keys.foreach(readersOf.addValue(_, id))
    resolved.queries.foreach(askersOf.addValue(_, id))
    resolved.films.foreach(filmReadersOf.addValue(_, id))
  }
}

object IncrementalResolver {

  /** `listings` with one listing per key, the one a whole resolve keeps ([[Listing.distinct]]), in their order: as given
   *  when no key repeats, the common case. */
  private[identity] def onePerKey(listings: Seq[Listing]): Seq[Listing] =
    if listings.iterator.map(_.key).distinct.size == listings.size then listings
    else { val kept = Listing.distinct(listings).toSet; listings.filter(kept).distinctBy(_.key) }
  /** One listing key's entry: the listing held (null once released) and its family (-1 for none). */
  private final class Keyed { var listing: Listing | Null = null; var family: Int = -1 }

  /** The most listings resolved together — in a full build or an event's update alike. A region is
   *  bounded by it unless one family is larger; 2,000 took over a minute a region in production. */
  val RegionBatch = 500

  /** The version of the rules a model's families are decided under: the resolver's code
   *  ([[IdentityRules.codeVersion]]), the calibration and decorations it runs with, the pins, and the title-rule rows read
   *  outside the country's normaliser ([[TitleRuleRecord.relayVersion]]). Stored families decided under another version
   *  are re-resolved on restore. The country's own title rules are not in it: the store records them apart
   *  ([[TitleRuleRecord]]), and a change to them re-resolves only the families that read what moved. */
  def rulesVersion(code: String, calibration: IdentityCalibration, decorations: TitleDecorations, pins: PinConstraints): String =
    Seq(code, calibration.hashCode.toString, decorations.hashCode.toString, pins.hashCode.toString, TitleRuleRecord.relayVersion).mkString(":")

  /** How many of the largest families, and of each one's busiest nodes, the model reports. */
  val Largest = 3

  /** One family's size: its listings, evidence nodes and block keys, and the nodes most of its
   *  listings share (node key → listings). */
  final case class FamilySize(listings: Int, nodes: Int, blockKeys: Int, busiest: Seq[(String, Int)]) {
    // A node key joins its evidence fields with NULs and repeats its title across them: the first
    // field, the title as published, is what a log reader needs.
    def render: String = s"$listings listings / $nodes nodes / $blockKeys keys (${busiest.map { case (node, n) => s"${node.takeWhile(_ != '\u0000')}×$n" }.mkString(", ")})"
  }

  /** The model's largest families, the most nodes any family holds, and how many families are
   *  larger than one region (the model's `regionBatch` listings). */
  final case class FamilySizes(largest: Seq[FamilySize], largestNodes: Int, large: Int, regionBatch: Int) {
    def largestListings: Int = largest.headOption.fold(0)(_.listings)
    def render: String = s"$large families over $regionBatch listings; largest ${if largest.isEmpty then "none" else largest.map(_.render).mkString("; ")}"
  }

  /** Seconds spent in each part of the model's work. */
  final class Timings {
    private val contexts, resolving, slicing = tools.Stopwatch.total()
    // The slowest region resolves: (seconds, listings), the costliest few kept.
    private val slowest = new java.util.concurrent.atomic.AtomicReference[List[(Double, Int)]](Nil)
    def context[A](body: => A): A  = contexts(body)
    def resolves[A](listings: Int)(body: => A): A = {
      val started = tools.Stopwatch.start()
      try resolving(body) finally { val took = (started.seconds, listings); slowest.updateAndGet(held => (took :: held).sortBy(-_._1).take(5)); () }
    }
    def slices[A](body: => A): A   = slicing(body)
    def render: String = f"context ${contexts.seconds}%.1fs, resolves ${resolving.seconds}%.1fs, slices ${slicing.seconds}%.1fs; " +
      s"slowest regions ${slowest.get.map { case (s, n) => f"$s%.1fs/$n" }.mkString(" ")}"
  }

  /** The teeth tests' mutants: each drops one reason a family is re-resolved, and the
   *  event-sequence spec must catch it. */
  enum Mutation derives CanEqual {
    case None
    /** A family whose slice of the corpus context changed is left as it was. */
    case IgnoreContext
    /** A re-resolved family never pulls in a family it now shares a block key with. */
    case NoExpansion
    /** A restart takes every stored family as it was, whatever its corpus facts now read. */
    case TrustStored
    /** A restart under other title rules keeps a family whatever titles it read through the title forms. */
    case IgnoreTitleForms
    /** A restart under other title rules keeps a family whatever its members now read as. */
    case IgnoreMembers
  }
}
