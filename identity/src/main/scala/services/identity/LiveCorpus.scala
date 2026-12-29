package services.identity

import scala.collection.immutable.ArraySeq
import scala.collection.mutable

import models.{ListingKey, TmdbId}
import services.identity.measures.{BannerHouses, Candidate, Evidence, EvidenceNode, Film, IdentityMeasures, Listing, MeasuredListing, StageRelays}
import services.identity.vocabulary.MultiMaps.*
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, FamilyClosure, Hit, NodeId, PinConstraints, Question, TitleDecorations}
import services.titles.TitleForms

/**
 * The corpus context ([[CorpusContext]]) kept current event by event: every fact is held per key —
 * a node, a question, a film, a title key, a banner — and an event re-derives only the keys it
 * reaches, along the facts' own dependencies:
 *
 *   listing → its node → the node's questions and their answers → the films they name (hits, record)
 *     → the venue titles of every title key whose original files one of them → each film's candidate
 *     → the billings of every node reaching it → each banner's house.
 *
 * Every derivation is the whole-corpus one applied to one key's inputs (`Candidate.of`,
 * `IdentityMeasures.venueTitles`, `Houses.learn`), so the context equals [[CorpusContext.of]] of the
 * listings held — `LiveCorpusSpec` asserts it after every event.
 */
private[identity] final class LiveCorpus(normalizer: TitleForms, pins: PinConstraints,
                                         decorations: TitleDecorations,
                                         slices: LiveCorpus.Slices = LiveCorpus.Slices.Default) extends CorpusContext {
  import LiveCorpus.FilmMap

  private type NodeKey = (String, Set[String])
  /** A node's listings, and the one key instance every one of them is filed under. */
  private final class Members(val key: NodeKey) { val held = mutable.TreeMap.empty[Listing, Listing] }

  private final class Node(val node: EvidenceNode, val queries: Seq[CandidateQuery], val reached: TmdbId.Ascending) {
    def id: NodeId        = node.id
    val titleKey: String  = CorpusContext.titleOf(node)
    val whole: String     = normalizer.sanitize(node.evidence.cleanTitle)
    val pieces: Set[String] = CorpusContext.piecesOf(node, normalizer.sanitize)
    def translated: Boolean = node.evidence.measured.originalTitle.nonEmpty
  }

  // listings and nodes
  // per listing only the node it is one of; evidence per node — its head listing's, which is the node's
  private val listings = mutable.HashMap.empty[ListingKey, NodeKey]
  private val heads    = mutable.HashMap.empty[NodeKey, (ListingKey, Evidence)]
  private val members  = mutable.HashMap.empty[NodeKey, Members]
  private val nodes    = mutable.HashMap.empty[NodeKey, Node]
  // questions and films — never a question's whole answer, which the lookups keep: only the films it
  // named, and per film the best hit it gave (all `Candidate.of` reads: the most popular hit first), holding its record's
  // own title, original title and year once the record is read (`Film.sharingRecord`)
  private val askers   = mutable.HashMap.empty[CandidateQuery, Set[NodeKey]]
  private val named    = mutable.HashMap.empty[CandidateQuery, Option[Seq[TmdbId]]]
  private val bestHits = FilmMap.empty[Map[CandidateQuery, Hit]]
  private val records  = FilmMap.empty[Answer[Option[Film]]]
  private val base     = FilmMap.empty[Candidate]
  private val reachers = FilmMap.empty[Set[NodeKey]]
  // A season-naming node's banner bills every recorded production of its work that season, not only
  // the ones it reached (`CorpusContext.billedFilms`): both sides by (work, season) pair, never per node.
  private val seasonNodes = mutable.HashMap.empty[(String, Int), Set[NodeKey]]
  private val seasonFilms = mutable.HashMap.empty[(String, Int), Set[TmdbId]]
  // venue titles: the translated nodes under each title key, their origins, the films under each key
  private val translatedBy  = mutable.HashMap.empty[String, Set[NodeKey]]
  private val originsOfKey  = mutable.HashMap.empty[String, Set[String]]
  private val keysOfOrigin  = mutable.HashMap.empty[String, Set[String]]
  private val filmsByKey    = mutable.HashMap.empty[String, Set[TmdbId]]
  private val venueTitlesOf = FilmMap.empty[Map[String, Seq[String]]]
  private val titledBy      = mutable.HashMap.empty[String, Set[TmdbId]]
  private val candidates    = FilmMap.empty[Candidate]
  // houses, title groups, whole titles, reached-by-title
  private val billingsOf   = mutable.HashMap.empty[NodeKey, Seq[StageRelays.Billing]]
  private val byBanner     = mutable.HashMap.empty[String, Map[NodeKey, Seq[StageRelays.Billing]]]
  private val houseOf      = mutable.HashMap.empty[String, String]
  private val rankingOf    = mutable.HashMap.empty[String, Seq[BannerHouses.Contender]]
  private val groups       = mutable.HashMap.empty[String, mutable.TreeMap[NodeId, Seq[(String, MeasuredListing)]]]
  private val wholes       = mutable.HashMap.empty[String, Int]
  // per title piece, the whole titles carrying it, with how many nodes carry each (`segmentSpread`)
  private val spreads      = mutable.HashMap.empty[String, mutable.HashMap[String, Int]]
  private val reachedByKey = mutable.HashMap.empty[String, mutable.TreeMap[NodeId, Set[TmdbId]]]

  // ── CorpusContext ───────────────────────────────────────────────────────────────────────────
  // The records are kept LEAN: every reader — a region's resolve, the billings, the venue titles —
  // gets a fresh copy of the film, whose cached title forms are computed for that use and dropped
  // with it, never kept on the ~30k resident records (1.6M strings on the UK corpus when they were).
  def candidate(id: TmdbId): Option[Candidate] = candidates.get(id).map(fresh)
  /** The records of `ids` the corpus holds, each a fresh copy ([[candidate]]). */
  def films(ids: Seq[TmdbId]): Map[TmdbId, Film] = ids.flatMap(id => candidate(id).map(id -> _.film)).toMap
  // Read many times per resolve, changed per event: each view is built once after it changes. An update's regions may be
  // resolved side by side (IncrementalResolver's `regionThreads`), each reading them -- so the views, the only state that
  // phase writes, are concurrent; every other map is written by the model's thread between resolves alone, before the
  // regions are handed to their pool. A view built twice by two regions at once is built alike: a function of those maps.
  private val housesView  = new java.util.concurrent.atomic.AtomicReference[Option[BannerHouses]](None)
  private val groupView   = new java.util.concurrent.ConcurrentHashMap[String, Seq[(String, MeasuredListing)]]
  private val reachedView = new java.util.concurrent.ConcurrentHashMap[String, Seq[(NodeId, Set[TmdbId])]]
  def houses: BannerHouses = housesView.get.getOrElse { val built = BannerHouses(houseOf.toMap); housesView.set(Some(built)); built }
  def houseRanking: Map[String, Seq[BannerHouses.Contender]] = rankingOf.toMap
  def titleGroup(key: String): Seq[(String, MeasuredListing)] =
    groupView.computeIfAbsent(key, key => groups.get(key).fold(Seq.empty)(_.values.flatten.toSeq))
  def wholeTitle(sanitised: String): Boolean = wholes.contains(sanitised)
  def segmentSpread(sanitised: String): Int = spreads.get(sanitised).fold(0)(_.size)
  def reachedBy(key: String): Seq[(NodeId, Set[TmdbId])] = reachedView.computeIfAbsent(key, key => reachedByKey.get(key).fold(Seq.empty)(_.toSeq))
  def ranked(query: CandidateQuery): Option[Seq[TmdbId]] = named.get(query).flatten
  override def evidenceOf(listing: Listing): Option[Evidence] =
    listings.get(listing.key).flatMap(heads.get).collect { case (head, evidence) if head == listing.key => evidence }
  /** The node a held listing is one of, as text ([[CandidateGeneration.nodeKeyText]]). */
  def nodeKeyOf(key: ListingKey): Option[String] =
    listings.get(key).map(CandidateGeneration.nodeKeyText)
  /** `keys`, held, split by the title keys their nodes block under (`TitleLinks.titleKeys`): the
   *  families they seed before any match grows one — what a full build resolves one at a time. */
  def titleComponents(keys: Iterable[ListingKey]): Seq[Seq[ListingKey]] = {
    val wanted = keys.toSet
    // The nodes holding them, found through each listing's node key — not a scan of every node held,
    // which each event's update paid even when it brought no loose listing.
    val held   = wanted.iterator.flatMap(listings.get).toSet.iterator.flatMap(nodes.get)
    val byNode = held.map(live =>
      live.id -> (live.node.listings.map(_.key).filter(wanted), TitleLinks.titleKeys(live.node, normalizer, pins, wholeTitle, bannerSegment))).toMap
    FamilyClosure.families(byNode.map { case (id, (_, blockKeys)) => id -> blockKeys }).groupMap(_._2)(_._1).toSeq.sortBy(_._1)
      .map { case (_, ids) => ids.toSeq.sorted.flatMap(id => byNode(id)._1) }
  }

  /** How many nodes the listings held make. */
  def nodeCount: Int = nodes.size
  /** The questions a node asked whose answer is not known, and the named films whose record is not. */
  def gaps: AnswersChanged =
    AnswersChanged(named.collect { case (query, None) => query }.toSet, records.collect { case (id, answer) if !answer.isAnswered => id }.toSet)
  /** Is `question` one of [[gaps]]: asked, and held here unanswered? */
  def holdsOpen(question: Question): Boolean = question match {
    case Question.Candidate(query) => named.get(query).contains(None)
    case Question.FilmRecord(id)   => records.get(id).exists(!_.isAnswered)
    case _                         => false
  }

  // ── events ──────────────────────────────────────────────────────────────────────────────────
  // Each read through `lookups`, the answers of the event's batch (`IncrementalResolver`'s BatchAnswers):
  // the context and the batch's regions read one version of every answer.
  def seen(arrived: Seq[Listing], lookups: IdentityLookups): CorpusContext.Changed = {
    val touched = mutable.HashSet.empty[NodeKey]
    // A slice of detail pages at a time: what a round fetches is bounded, however many listings arrive.
    arrived.grouped(slices.details).foreach { slice =>
      val details = lookups.detailsOf(slice)
      slice.foreach { listing =>
        listings.remove(listing.key).foreach(key => touched += leave(listing.key, key))
        val evidence = Evidence.of(listing, details(listing.key), decorations)
        val derived  = CandidateGeneration.nodeKey(listing, evidence, pins)
        val group    = members.getOrElseUpdate(derived, new Members(derived))
        // The node's own key instance, not this listing's equal copy: one per node, not per listing.
        val key      = group.key
        listings(listing.key) = key
        val held = group.held
        held(listing) = listing
        if held.headOption.exists(_._2.key == listing.key) then heads(key) = listing.key -> evidence
        touched += key
      }
    }
    refresh(touched.toSet, Set.empty, Set.empty, lookups)
  }

  def gone(keys: Seq[ListingKey], lookups: IdentityLookups): CorpusContext.Changed = {
    val left = keys.flatMap(key => listings.remove(key).map(leave(key, _))).toSet
    lookups.released(Nil, Nil, keys)
    refresh(left, Set.empty, Set.empty, lookups)
  }

  def answered(changed: AnswersChanged, lookups: IdentityLookups): CorpusContext.Changed =
    refresh(Set.empty, changed.queries.filter(askers.contains), changed.films.filter(bestHits.contains), lookups)

  private def leave(listing: ListingKey, key: NodeKey): NodeKey = {
    members.get(key).map(_.held).foreach { held =>
      held.find(_._2.key == listing).foreach { case (sorted, _) => held.remove(sorted): Unit }
      if held.isEmpty then { members.remove(key): Unit; heads.remove(key): Unit }
    }
    key
  }

  private def derive(listing: Listing, lookups: IdentityLookups): Evidence =
    Evidence.of(listing, if lookups.hasDetail(listing) then lookups.detail(listing).answered.flatten else None, decorations)

  /** Re-derive what the touched nodes, re-answered questions and re-recorded films reach; the keys
   *  whose facts moved. */
  private def refresh(touched: Set[NodeKey], reasked: Set[CandidateQuery], rerecorded: Set[TmdbId], lookups: IdentityLookups): CorpusContext.Changed =
    new Refresh(touched, reasked, rerecorded, lookups).changed

  /** One [[refresh]]: its steps, in order, over what it has found moved so far. */
  private final class Refresh(touched: Set[NodeKey], reasked: Set[CandidateQuery], rerecorded: Set[TmdbId], lookups: IdentityLookups) {
    private val films     = mutable.HashSet.empty[TmdbId] ++ rerecorded
    private val titleKeys = mutable.HashSet.empty[String]
    private val segments  = mutable.HashSet.empty[String]
    private val moved     = mutable.HashSet.empty[TmdbId]
    private val rebuilt   = touched ++ reasked.flatMap(askers.getOrElse(_, Set.empty))
    // 1. nodes: unhook the old, re-ask what was asked anew, hook the new — noting each touched piece's
    // banner and recurring bits before, so a piece crossing `CorpusContext.BannerSpread`, `TagSpread` or `PieceSpread`
    // dirties the families reading it
    private val bannersBefore = mutable.HashMap.empty[String, (Boolean, Boolean, Boolean)]
    private def bits(piece: String) = (bannerSegment(piece), recurringSegment(piece), repeatedSegment(piece))
    private def noteBefore(pieces: Set[String]): Unit = pieces.foreach(piece => bannersBefore.getOrElseUpdate(piece, bits(piece)))

    def changed: CorpusContext.Changed = {
      rebuildNodes()
      val filedUnder = refile()
      val billed     = recandidate(retitled(filedUnder))
      val banners    = rebill(billed)
      relearnHouses(banners)
      titleKeys.foreach { key => groupView.remove(key); reachedView.remove(key) }
      segments ++= crossed
      CorpusContext.Changed(titleKeys.toSet, segments.toSet, banners.toSet, moved.toSet)
    }

    /** The pieces whose banner and recurring bits moved since [[noteBefore]] noted them. */
    private def crossed: Iterable[String] = bannersBefore.collect { case (piece, before) if bits(piece) != before => piece }

    private def rebuildNodes(): Unit = {
      rebuilt.foreach(key => nodes.remove(key).foreach(old => { noteBefore(old.pieces); films ++= unlink(key, old, lookups); titleKeys += old.titleKey; segments += old.whole }))
      val built = rebuilt.toSeq.flatMap(key => members.get(key).map(_.held).flatMap { held =>
        val listed  = held.values.toSeq
        listed.headOption.map { first =>
          val head    = heads.get(key).filter(_._1 == first.key).map(_._2).getOrElse(derive(first, lookups))
          heads(key)  = first.key -> head
          val node    = new EvidenceNode(head, listed)
          (key, node, CandidateQueries.of(node.evidence))
        }
      })
      // A slice of nodes at a time, its answers read for that slice only and dropped with it: a
      // refresh of the whole corpus (a take-up) never holds every answer at once.
      built.grouped(slices.nodes).foreach(linkSlice)
    }

    private def linkSlice(slice: Seq[(NodeKey, EvidenceNode, Seq[CandidateQuery])]): Unit = {
      val answers = lookups.searchesOf(slice.flatMap(_._3).distinct)
      val answer  = (query: CandidateQuery) => answers(query)
      slice.foreach { case (key, node, queries) =>
        // Film ids kept unboxed (ascending as `reached` gives them): a TMDB id is above the JVM's
        // small-integer cache, so a Set[TmdbId] of them held one Integer object per id for the node's lifetime. The one
        // instance `reachedByKey` files too.
        val live = new Node(node, queries, TmdbId.Ascending.from(
          CandidateGeneration.reached(CandidateGeneration.ownSearch(queries, answer), CandidateGeneration.ownWalk(queries, answer))))
        nodes(key) = live
        noteBefore(live.pieces)
        films ++= link(key, live, answer)
        titleKeys += live.titleKey
        segments += live.whole
      }
    }

    // 2. films: each one's base candidate, and the title keys it files under — a fallback source's film none: it is a
    // candidate only a no-match's fallback scores, never a record the corpus's titles, seasons or houses are read off
    private def filmKeysOf(candidate: Candidate) = if candidate.isFallback then Set.empty[String] else candidate.film.ownTitleKeys

    /** Each touched film's base candidate made again: the title keys they were or are filed under. A slice of films at
     *  a time: the records it reads anew read first, then each film refiled over them, then the records of the films no
     *  search reaches any more released. */
    private def refile(): mutable.HashSet[String] = {
      val filedUnder = mutable.HashSet.empty[String]
      films.toSeq.sorted.grouped(slices.records).foreach { slice =>
        val reread = slice.filter(readsRecord)
        val fresh  = lookups.recordsOf(reread)
        lookups.released(Nil, refiled(slice, fresh, filedUnder), Nil)
      }
      filedUnder
    }

    /** Whether film `id`'s record is read anew: it was re-recorded or never read. A film no search reaches any more was read
     *  while one did, and `answered` only names films a search reaches, so neither holds of it. */
    private def readsRecord(id: TmdbId): Boolean = rerecorded(id) || !records.contains(id)

    /** `slice`'s films refiled, each record read anew taken from `fresh`: each one's base candidate made again, the
     *  title keys it was or is filed under noted in `filedUnder`. The films no search reaches any more, whose records
     *  are dropped. */
    private def refiled(slice: Seq[TmdbId], fresh: Map[TmdbId, Answer[Option[Film]]], filedUnder: mutable.HashSet[String]): Seq[TmdbId] =
      slice.filter { id =>
        base.remove(id).foreach(old => filmKeysOf(old).foreach { key => filedUnder += key; filmsByKey.removeValue(key, id) })
        bestHits.get(id) match {
          case Some(held) =>
            fresh.get(id).foreach(record => records(id) = record)
            val byQuery   = Film.sharingRecord(held, records(id))
            bestHits(id)  = byQuery
            val candidate = Candidate.of(id, byQuery.values.toSeq, records(id))
            base(id) = candidate
            filmKeysOf(candidate).foreach { key => filedUnder += key; filmsByKey.addValue(key, id) }
            false
          case None => records.remove(id): Unit; true
        }
      }

    /** 3. venue titles of every title key a touched node carries, whose original a touched film files under,
     *  or whose nodes reach a touched film (the titles their facts give it): the films retitled. */
    private def retitled(filedUnder: mutable.HashSet[String]): mutable.HashSet[TmdbId] = {
      val retitled  = mutable.HashSet.empty[TmdbId] ++ films
      val reachKeys = films.iterator.flatMap(id => reachers.getOrElse(id, Set.empty)).flatMap(nodes.get).map(_.titleKey)
      (titleKeys ++ filedUnder.flatMap(keysOfOrigin.getOrElse(_, Set.empty)) ++ reachKeys).foreach(key => retitled ++= retitle(key))
      retitled
    }

    /** 4. candidates; a changed one re-bills every node reaching it. The nodes to bill again. */
    private def recandidate(retitled: mutable.HashSet[TmdbId]): mutable.HashSet[NodeKey] = {
      val billed = mutable.HashSet.empty[NodeKey] ++ rebuilt
      retitled.foreach { id =>
        // A film no venue titles is its base candidate itself, not an equal copy of it: one Candidate per record.
        val next = base.get(id).map(candidate => venueTitlesOf.get(id).fold(candidate)(titles => candidate.copy(film =
          IdentityMeasures.withVenueTitles(candidate.film, titles.values.flatten.toSeq.distinct.sorted))))
        // Held even when equal to the one held: the base's own instance, not an equal one an earlier refile made.
        val held = next.fold(candidates.remove(id))(candidate => candidates.put(id, candidate))
        if next != held then {
          def seasonWorksOf(candidate: Candidate) = if candidate.isFallback then Set.empty[(String, Int)] else StageRelays.seasonWorks(candidate.film)
          val before = held.toSeq.flatMap(seasonWorksOf)
          val after  = next.toSeq.flatMap(seasonWorksOf)
          before.foreach(pair => seasonFilms.removeValue(pair, id))
          after.foreach(pair => seasonFilms.addValue(pair, id))
          billed ++= reachers.getOrElse(id, Set.empty) ++ (before ++ after).distinct.flatMap(seasonNodes.getOrElse(_, Set.empty))
          moved += id
        }
      }
      billed
    }

    /** 5. billings of every node `billed`: the banners whose billings moved. */
    private def rebill(billed: mutable.HashSet[NodeKey]): mutable.HashSet[String] = {
      val banners = mutable.HashSet.empty[String]
      val billedOn = billed.iterator.flatMap(key => nodes.get(key).map(live => key -> CorpusContext.billedFilms(live.reached.ascending,
        live.node.evidence.measured, seasonFilms.getOrElse(_, Set.empty)).filter(candidates.contains))).toMap
      val billedBy = billingsByFilm(billedOn)
      billed.foreach { key =>
        billingsOf.remove(key).foreach(_.map(_.listingHouse).distinct.foreach { banner =>
          banners += banner; byBanner.removeEntry(banner, key) })
        nodes.get(key).foreach { _ =>
          val byFilm   = billedBy.getOrElse(key, Map.empty)
          val billings = billedOn.getOrElse(key, Nil).flatMap(byFilm.getOrElse(_, Nil))
          if billings.nonEmpty then {
            billingsOf(key) = billings
            billings.groupBy(_.listingHouse).foreach { case (banner, own) =>
              banners += banner; byBanner.addEntry(banner, key -> own) }
          }
        }
      }
      banners
    }

    /** Film by film: each copied once, billed against every node here that reaches it, and dropped —
     *  a take-up bills every node, and a film reached by many nodes derived its title forms again for
     *  each (6 of a UK take-up's 16 s). A node's billings are its films' in its reached order, which is
     *  `Houses.evidence` over them all. */
    private def billingsByFilm(billedOn: Map[NodeKey, Seq[TmdbId]]): mutable.HashMap[NodeKey, Map[TmdbId, Seq[StageRelays.Billing]]] = {
      val billedBy  = mutable.HashMap.empty[NodeKey, Map[TmdbId, Seq[StageRelays.Billing]]]
      val billersOf = billedOn.toSeq.flatMap { case (key, ids) => ids.map(_ -> key) }.groupMap(_._1)(_._2)
      billersOf.foreach { case (id, keys) =>
        val film = fresh(candidates(id)).film
        keys.foreach { key =>
          val own = BannerHouses.evidence(nodes(key).node.evidence.measured, Seq(film)).toSeq
          if own.nonEmpty then billedBy.addEntry(key, id -> own)
        }
      }
      billedBy
    }

    /** Each touched banner's house, and its ranking. */
    private def relearnHouses(banners: mutable.HashSet[String]): Unit = {
      banners.foreach { banner =>
        val evidence = byBanner.getOrElse(banner, Map.empty).values.flatten.toSeq
        BannerHouses.learn(evidence).of.get(banner).fold(houseOf.remove(banner))(house => houseOf.put(banner, house)): Unit
        BannerHouses.ranking(evidence).get(banner).fold(rankingOf.remove(banner))(ranked => rankingOf.put(banner, ranked)): Unit
      }
      if banners.nonEmpty then housesView.set(None)
    }
  }

  private def fresh(candidate: Candidate): Candidate = candidate.copy(film = candidate.film.copy())

  /** Unhook a node from every per-key fact; the films whose hits it took away. */
  private def unlink(key: NodeKey, old: Node, lookups: IdentityLookups): Set[TmdbId] = {
    old.queries.foreach(query => askers.removeValue(query, key))
    val dropped = old.queries.filterNot(askers.contains).distinct
    lookups.released(dropped, Nil, Nil)
    val films   = dropped.flatMap(query => named.remove(query).flatten.getOrElse(Nil)).toSet
    films.foreach(id => bestHits.updateWith(id)(_.map(_ -- dropped).filter(_.nonEmpty)))
    old.reached.foreach(id => reachers.removeValue(id, key))
    StageRelays.seasonWorks(old.node.evidence.measured).foreach(pair => seasonNodes.removeValue(pair, key))
    groups.get(old.titleKey).foreach { byNode => byNode.remove(old.id): Unit; if byNode.isEmpty then { groups.remove(old.titleKey): Unit } }
    if old.whole.nonEmpty then wholes.countDown(old.whole)
    old.pieces.foreach(piece => spreads.get(piece).foreach { byWhole =>
      byWhole.countDown(old.whole); if byWhole.isEmpty then { spreads.remove(piece): Unit } })
    reachedByKey.get(old.titleKey).foreach { byNode => byNode.remove(old.id): Unit; if byNode.isEmpty then { reachedByKey.remove(old.titleKey): Unit } }
    if old.translated then translatedBy.removeValue(old.titleKey, key)
    films
  }

  /** Hook a node into every per-key fact; the films its answers name. A question another node
   *  already asked is filed already. */
  private def link(key: NodeKey, live: Node, answer: CandidateQuery => Answer[Seq[Hit]]): Set[TmdbId] = {
    val films = live.queries.distinct.filterNot(askers.contains).flatMap { query =>
      val known  = answer(query).answered
      val byFilm = known.getOrElse(Nil).groupBy(_.tmdbId)
      named(query) = known.map(hits => ArraySeq.from(CandidateGeneration.ranked(hits)))
      byFilm.map { case (id, hits) =>
        Hit.best(hits).foreach(best => bestHits.addEntry(id, query -> best)); id }
    }.toSet
    live.queries.foreach(query => askers.addValue(query, key))
    live.reached.foreach(id => reachers.addValue(id, key))
    StageRelays.seasonWorks(live.node.evidence.measured).foreach(pair => seasonNodes.addValue(pair, key))
    groups.getOrElseUpdate(live.titleKey, mutable.TreeMap.empty)(live.id) = live.node.listings.map(listing => Backer.of(listing) -> live.node.evidence.measured)
    if live.whole.nonEmpty then wholes.countUp(live.whole)
    live.pieces.foreach(piece => spreads.getOrElseUpdate(piece, mutable.HashMap.empty).countUp(live.whole))
    if live.titleKey.nonEmpty then reachedByKey.getOrElseUpdate(live.titleKey, mutable.TreeMap.empty)(live.id) = live.reached
    if live.translated then translatedBy.addValue(live.titleKey, key)
    films
  }

  /** The venue titles title key `key` gives — `venueTitles` over its translated nodes and the films
   *  filed under their originals' keys; the films whose venue titles moved. */
  private def retitle(key: String): Set[TmdbId] = {
    val translated = translatedBy.getOrElse(key, Set.empty).toSeq.flatMap(nodes.get).sortBy(_.id).map(_.node.evidence.measured)
    val origins    = translated.flatMap(_.originalTitle).map(IdentityMeasures.key).filter(_.nonEmpty).toSet
    originsOfKey.getOrElse(key, Set.empty).diff(origins).foreach(origin => keysOfOrigin.removeValue(origin, key))
    origins.foreach(origin => keysOfOrigin.addValue(origin, key))
    if origins.isEmpty then { originsOfKey.remove(key): Unit } else originsOfKey(key) = origins
    val films  = origins.flatMap(filmsByKey.getOrElse(_, Set.empty)).toSeq.sorted.flatMap(id => base.get(id).map(candidate => id -> fresh(candidate).film))
    // The title key's own nodes (as `groups` holds them, by node id) and what their title searches found.
    val keyed  = groups.get(key).toSeq.flatMap(_.valuesIterator.flatMap(_.headOption.map(_._2)))
    val found  = keyed.flatMap(CorpusContext.searchFound(_, query => named.get(query).flatten))
    val next   = (IdentityMeasures.venueTitles(translated, films).toSeq.flatMap { case (id, titles) => titles.map(id -> _) } ++
      CorpusContext.titlesByFacts(keyed, found, base.get(_).map(fresh))).groupMap(_._1)(_._2).map { case (id, titles) => id -> titles.distinct.sorted }
    val before = titledBy.getOrElse(key, Set.empty)
    if next.isEmpty then { titledBy.remove(key): Unit } else titledBy(key) = next.keySet
    (before ++ next.keys).filter { id =>
      val titles = next.getOrElse(id, Nil)
      val moved  = venueTitlesOf.get(id).flatMap(_.get(key)).getOrElse(Nil) != titles
      venueTitlesOf.updateWith(id)(held => Some(held.getOrElse(Map.empty) - key ++ Option.when(titles.nonEmpty)(key -> titles)).filter(_.nonEmpty)): Unit
      moved
    }
  }
}

private[identity] object LiveCorpus {
  /** Per film, its id held unboxed (a `LongMap`): the corpus keeps ~30k films in each of its maps. */
  final class FilmMap[V] private (held: mutable.LongMap[V]) extends mutable.AbstractMap[TmdbId, V] {
    override def contains(film: TmdbId): Boolean = held.contains(film.value)
    def get(film: TmdbId): Option[V]             = held.get(film.value)
    def addOne(entry: (TmdbId, V)): this.type    = { held(entry._1.value) = entry._2; this }
    def subtractOne(film: TmdbId): this.type     = { held -= film.value; this }
    def iterator: Iterator[(TmdbId, V)]          = held.iterator.map { case (film, value) => TmdbId(film.toInt) -> value }
    override def update(film: TmdbId, value: V): Unit = held(film.value) = value
    override def knownSize: Int                  = held.size
  }
  object FilmMap { def empty[V]: FilmMap[V] = new FilmMap(mutable.LongMap.empty[V]) }

  /** How many nodes, detail pages and records one fetch — and one slice's answers — may hold. */
  final case class Slices(nodes: Int, details: Int, records: Int)
  object Slices { val Default: Slices = Slices(nodes = 500, details = 1000, records = 2000) }
}
