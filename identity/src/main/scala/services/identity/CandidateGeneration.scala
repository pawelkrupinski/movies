package services.identity

import scala.collection.mutable

import models.{ListingKey, TmdbId}
import services.identity.measures.{Candidate, Evidence, EvidenceNode, FallbackIds, Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, NodeId, PinConstraints, Question, TitleDecorations}
import services.titles.TitleForms

/** Stage A of [[IdentityResolver]], decided over its answers: each listing's own detail page merged into its
 *  [[Evidence]], listings with identical evidence as one [[EvidenceNode]], every node's [[CandidateQueries]] asked — all
 *  of them, up front, in sorted order, none conditional on another's answer — and every film any answer names looked up
 *  once.
 *
 *  The answers are gathered in ROUNDS before anything decides ([[CandidateRounds]],
 *  docs/design/resolver-answer-snapshot.md): the listings' venue pages, then every node's searches, then the record of
 *  every hit, each one [[AnswerSource.fetch]]. The generation reads only the [[snapshot]] they make, never a lookup: a
 *  read outside it is a question the rounds did not gather, which no answer can stand for -- it fails
 *  ([[AnswerSnapshot.Missing]]). */
private[identity] final class CandidateGeneration(rounds: CandidateRounds.Gathered, val normalizer: TitleForms,
                                                  corpus: Option[CorpusContext]) {

  /** Every answer the rounds gathered: what this resolve decides over. */
  val snapshot: AnswerSnapshot = rounds.snapshot
  /** Are the films numbered by their TMDB ids ([[IdentityLookups.numbersFilmsByTmdbId]])? */
  val numbersFilmsByTmdbId: Boolean = rounds.numbersFilmsByTmdbId
  /** Whether `listing`'s venue page is to be read and not answered yet -- read meanwhile as no detail at all: a question
   *  a decision taking no film awaits ([[ResolverDecision.awaits]]). */
  def pagePending(listing: Listing): Boolean =
    snapshot.page(listing).getOrElse(throw AnswerSnapshot.Missing(Question.VenuePage(listing.key))).exists(_.isAwaited)
  val nodes: Seq[EvidenceNode] = rounds.nodes
  val nodeById = nodes.map(node => node.id -> node).toMap
  /** Each listing's node. */
  lazy val nodeOfListing: Map[ListingKey, EvidenceNode] = nodes.flatMap(node => node.listings.map(_.key -> node)).toMap

  val queriesOf: Map[NodeId, Seq[CandidateQuery]] = rounds.queriesOf
  /** The searches asked, in the order asked. */
  val issued: Seq[CandidateQuery] = rounds.asked
  val answers: Map[CandidateQuery, Answer[Seq[Hit]]] =
    issued.map(query => query -> snapshot.search(query).getOrElse(throw AnswerSnapshot.Missing(Question.Candidate(query)))).toMap
  /** Is `query`'s answer awaited: asked, not answered yet ([[Answer.isAwaited]])? */
  def awaitsAnswer(query: CandidateQuery): Boolean = answers(query).isAwaited
  /** How many films `query`'s answer named, once answered ([[Answer.answered]]). */
  def filmsFound(query: CandidateQuery): Option[Int] = answers.get(query).flatMap(_.answered).map(_.size)
  /** Is `shape`, sanitised, a piece the corpus bills beside two whole titles or more ([[CorpusContext.repeatedSegment]])? */
  def repeatedShape(shape: String): Boolean = context.repeatedSegment(normalizer.sanitize(shape))
  /** The hits `query` was answered with, none where it was not asked or not answered. */
  def answeredHits(query: CandidateQuery): Seq[Hit] = answers.get(query).flatMap(_.answered).getOrElse(Nil)

  /** What each node's own queries reached ([[CandidateGeneration.Reach]]). */
  val reach: Map[NodeId, CandidateGeneration.Reach] = nodes.map(node => node.id -> reachOf(queriesOf(node.id))).toMap
  /** What `queries` reached, from the answers this resolve holds: a node's own, or those of the evidence a family's scope
   *  reads it by (`FamilyScope.reach`) — a query no node asked is not answered (Unknown, never "answered empty"), and
   *  reaches nothing: [[CandidateGeneration.Reach.of]] reads only what answers hold. */
  def reachOf(queries: Seq[CandidateQuery]): CandidateGeneration.Reach =
    CandidateGeneration.Reach.of(queries, query => answers.getOrElse(query, Answer.Unknown))
  /** The films a fallback source lists under a node's search titles that TMDB holds no record of (the fallback ids an
   *  [[CandidateQuery.ImdbTitled]] answer carries): never in a TMDB pool, only what a cluster no TMDB film was taken for
   *  may fall back to. */
  val fallbackOf: Map[NodeId, Seq[TmdbId]] = nodes.map(node => node.id -> hitsOf(node.id).map(_.tmdbId).filter(FallbackIds.isFallback).distinct.sorted).toMap
  val hitsById = nodes.flatMap(node => hitsOf(node.id)).groupBy(_.tmdbId)
  /** Every hit a node's own queries' answers hold — none for a query not answered. */
  def hitsOf(nodeId: NodeId): Seq[Hit] = queriesOf(nodeId).flatMap(query => answers(query).answered.getOrElse(Nil))
  /** The record of every hit (round 3). A region reads its candidates from the corpus's context, which holds every
   *  record already, but its families' denials read the records its own hits name (`CopiedTitleDenial`), and a hit the
   *  context does not hold yet -- an answer filed after the context last heard of it (the fill files while the model
   *  drains) -- is read from them ([[candidateOf]]): one read of each record. Its event is queued, and re-resolves the
   *  family with the context that knows it. */
  val records: Map[TmdbId, Answer[Option[Film]]] =
    hitsById.keys.map(id => id -> snapshot.record(id).getOrElse(throw AnswerSnapshot.Missing(Question.FilmRecord(id)))).toMap
  val recorded: Map[TmdbId, Candidate] = hitsById.map { case (id, hits) => id -> Candidate.of(id, hits, records(id)) }
  /** Whether these listings are part of a larger corpus, read through its context. */
  def partOfCorpus: Boolean = corpus.isDefined
  /** Is a question the rounds gathered still a gap ([[Answer.Unknown]]): a page, search or record not answered yet? */
  def gap: Boolean = Iterator(snapshot.searches, snapshot.records, snapshot.pages).exists(_.valuesIterator.contains(Answer.Unknown))
  /** A whole resolve's lookup counts ([[Resolution]]): the film records it looked up, and the questions, venue pages and
   *  records it asked that went unanswered -- a region's records are its corpus's, none looked up here. */
  def filmLookups: Int    = if partOfCorpus then 0 else records.size
  def unknownQueries: Int = answers.count(!_._2.isAnswered)
  def unknownDetails: Int = snapshot.pages.count(!_._2.isAnswered)
  def unknownFilms: Int   = if partOfCorpus then 0 else records.count(!_._2.isAnswered)
  /** Every candidate a node's own evidence reached: its searches' and its walks'. */
  def reached(node: EvidenceNode): Seq[TmdbId] = CandidateGeneration.reached(reach(node.id).search, reach(node.id).walk)

  /** What these listings' families read from the whole corpus: `corpus` when they are part of a
   *  larger one, else their own. */
  val context: CorpusContext = corpus.getOrElse(CorpusContext.of(nodes, reached, recorded,
    query => answers.get(query).flatMap(_.answered).map(CandidateGeneration.ranked), normalizer.sanitize))
  // One instance of each record for this resolve's whole length, whatever the context hands out: the
  // title forms a record caches are computed once per resolve, not once per node that scores it.
  private val held = mutable.HashMap.empty[TmdbId, Option[Candidate]]
  /** A record with the titles the venues publish for it (`IdentityMeasures.venueTitles`): the context's, else -- a
   *  region's own hit filed since the context last heard of it -- this resolve's own ([[recorded]]). */
  def candidateOf(id: TmdbId): Option[Candidate] = held.getOrElseUpdate(id, context.candidate(id).orElse(if partOfCorpus then recorded.get(id) else None))
  /** A record some node reached: every one is known to the context, or filed since it last heard. */
  def candidateById(id: TmdbId): Candidate = candidateOf(id).getOrElse(throw new NoSuchElementException(s"no candidate $id in the corpus context"))
  /** The candidates the nodes of a node's IDENTICAL title (`IdentityMeasures.key`) reached by their
   *  own evidence — a credited director, a detail page's original title — that its own did not:
   *  "Vincent. Legenda oceanu" at a venue publishing nothing else searches empty (TMDB titles the
   *  film "The Last Whale Singer"), while the same title credited elsewhere walks its director to
   *  it. A path to a candidate, never evidence for it: the node scores it on its own facts (no
   *  search rank), and still denies it when they rule it out. */
  def sharedOf(node: EvidenceNode): Set[TmdbId] = context.sharedOf(node)
}

private[identity] object CandidateGeneration {
  /** Stage A over `ordered` (the listings in the order they are walked), its answers gathered from `lookups` in rounds
   *  first ([[CandidateRounds]]): the asking is this factory's, never the constructor's (CLAUDE.md, "No IO at construction"). */
  def gathered(ordered: Seq[Listing], lookups: IdentityLookups, normalizer: TitleForms, pins: PinConstraints, decorations: TitleDecorations,
               corpus: Option[CorpusContext] = None): CandidateGeneration =
    new CandidateGeneration(new CandidateRounds(lookups, pins, decorations).of(ordered, corpus), normalizer, corpus)
  /** Which node a listing is one of: identical evidence, and — a pinned listing being a node of
   *  its own kind — the same pins. */
  def nodeKey(listing: Listing, evidence: Evidence, pins: PinConstraints): (String, Set[String]) = (evidence.key, pins.blockKeys(listing.key))

  private val isTitle: CandidateQuery => Boolean = { case _: CandidateQuery.Title => true; case _ => false }
  /** Each candidate a node's own title searches named, at the best (1-based) rank any gave it. */
  def ownSearch(queries: Seq[CandidateQuery], answer: CandidateQuery => Answer[Seq[Hit]]): Map[TmdbId, Int] =
    queries.filter(isTitle).flatMap(query => answer(query).answered.getOrElse(Nil).zipWithIndex).groupMapReduce(_._1.tmdbId)(_._2 + 1)(math.min)
  /** Each candidate a node's other paths reached: its credited directors' filmographies, and the
   *  films IMDb lists under its title (found by their IMDb ids) — paths, never a search rank. */
  def ownWalk(queries: Seq[CandidateQuery], answer: CandidateQuery => Answer[Seq[Hit]]): Set[TmdbId] =
    queries.filterNot(isTitle).flatMap(query => answer(query).answered.getOrElse(Nil)).map(_.tmdbId).filterNot(FallbackIds.isFallback).toSet
  /** What a node's queries reached: each film its title searches named, at its best rank ([[ownSearch]]); the films its
   *  other paths reached ([[ownWalk]]); the films the people it credits — found by its OWN spelling of their names —
   *  directed or wrote; the films that were the ONLY result of one of its title searches; the films IMDb suggests for
   *  its own title, in IMDb's order; and the films IMDb lists under one of its search titles in some language
   *  ([[CandidateQuery.ImdbTitled]]), each with those titles. An IMDb-titled film is an ordinary candidate, scored on the
   *  listing's facts and counted as a rival like any other: what IMDb's title alone may do is `Acceptance.imdbSuggested`'s
   *  titled rung. */
  final case class Reach(search: Map[TmdbId, Int], walk: Set[TmdbId], directed: Set[TmdbId], soleResults: Set[TmdbId], imdbSuggested: Seq[TmdbId],
                         imdbTitled: Map[TmdbId, Set[String]], soleQueries: Map[TmdbId, Set[String]] = Map.empty) {
    /** The films that were the only result of a title search other than those `excluded` names. */
    def soleResultsBeside(excluded: String => Boolean): Set[TmdbId] =
      soleQueries.collect { case (id, texts) if texts.exists(text => !excluded(text)) => id }.toSet
    /** The films only IMDb's suggestions reached — no title search and no director walk. */
    lazy val imdbOnly: Set[TmdbId] = imdbSuggested.toSet -- search.keySet -- directed
  }
  object Reach {
    def of(queries: Seq[CandidateQuery], answer: CandidateQuery => Answer[Seq[Hit]]): Reach = {
      def answered(query: CandidateQuery) = answer(query).answered.getOrElse(Nil)
      Reach(ownSearch(queries, answer), ownWalk(queries, answer),
        queries.collect { case query: CandidateQuery.Director => answered(query).map(_.tmdbId) }.flatten.toSet,
        queries.filter(isTitle).flatMap(query => answer(query).answered.map(_.map(_.tmdbId).distinct)).collect { case Seq(id) => id }.toSet,
        queries.collect { case query: CandidateQuery.Imdb => answered(query).map(_.tmdbId) }.flatten.distinct,
        queries.collect { case query @ CandidateQuery.ImdbTitled(title) => answered(query).map(_.tmdbId).filterNot(FallbackIds.isFallback).map(_ -> title) }
          .flatten.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap,
        queries.collect { case query @ CandidateQuery.Title(text) => answered(query).map(_.tmdbId).distinct match {
          case Seq(id) => Some(id -> text)
          case _       => None
        } }.flatten.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap)
    }
  }
  /** Every candidate a node's own evidence reached: its searches' and its walks'. */
  def reached(ownSearch: Map[TmdbId, Int], ownWalk: Set[TmdbId]): Seq[TmdbId] = (ownSearch.keys ++ ownWalk).toSeq.distinct.sorted
  /** The films an answer names, best first. */
  def ranked(hits: Seq[Hit]): Seq[TmdbId] = hits.map(_.tmdbId).distinct
  /** A node's key as text: its evidence's, and its pins'. */
  def nodeKeyText(key: (String, Set[String])): String =
    // No pin (the usual case): the evidence's own key, the one instance every listing of the node shares.
    if key._2.isEmpty then key._1 else (key._1 +: key._2.toSeq.sorted).mkString("\u0000")
}
