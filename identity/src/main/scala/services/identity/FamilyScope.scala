package services.identity

import models.TmdbId
import scala.collection.mutable

import services.identity.measures.{Candidate, Evidence, EvidenceNode, MeasuredListing, RelayStage, Scored, SearchMeasures, SourceReliability}
import services.identity.vocabulary.{CatalogueId, Denial, NodeId}

/** One family's scoring: every member node's candidates — the family's pool — scored on the node's
 *  own evidence ([[of]]), or on a cluster's evidence pooled into one listing ([[pooled]]). A `fallback` scope's pool is
 *  instead the members' fallback-source films ([[CandidateGeneration.fallbackOf]]), scored by the very same measures and
 *  denials: what a cluster no TMDB film was taken for may fall back to.
 *
 *  A film whose record is not answered yet is in the pool as its hits carry it, its record's facts unknown -- neither
 *  for it nor against it (the owner, 2026-10-31, identity-flips-structural step 6: decide from the inputs as they stand,
 *  unanswered questions treated as unknown). The decision is the same as on any other input, and Pending on the record
 *  ([[ResolverDecision.awaits]]): provisional until it is filed, never held to a previous take nor to none here (the agreement stage may serve a
 *  cluster that stood settled on a film that take, Pending, meanwhile: `agreement.AgreementStage.standing`). It replaces
 *  AGREE OR NONE (2026-10-29), which took no film where the pool with and without the pending films disagreed: UK
 *  flicks.co.uk "Rose (2023)" now serves "Rose Parade 2023", its search's one hit, provisionally until the parade's record
 *  denies it, and the pending tally (IdentityDrift) counts how often such a take differs from the final one. */
private[identity] final class FamilyScope(val members: Seq[EvidenceNode], scoring: CandidateScoring, acceptance: Acceptance,
                                          counted: () => Unit, related: () => Unit = () => (), poolOf: FamilyScope.PoolOf = FamilyScope.PoolOf.Reached) {
  import scoring.generation.{candidateById, candidateOf, fallbackOf, sharedOf}

  val pool: Seq[Candidate] =
    if poolOf == FamilyScope.PoolOf.Fallback then members.flatMap(member => fallbackOf(member.id)).distinct.sorted.flatMap(candidateOf)
    else members.flatMap(member => scoring.generation.reached(member)).distinct.sorted.map(candidateById)

  /** The pool as the members' titles relate to it: its records' qualifiers among them ([[FamilyPool.qualifiers]]). */
  val family: FamilyPool = new FamilyPool(pool, scoring.houses, related)
  private val links   = new FeedLinkOverrule(family, scoring)
  private val denials = new NodeDenials(scoring, links, family)

  /** Every candidate `subject`'s listing has an evidence path to, scored ([[ListingScoring]]); a `denial` marks, with its
   *  reason, the ones its node (`deniedByNode`: a pin, a venue's own name, an overruled feed link) or its own evidence
   *  rules out (`CandidateScoring.evidenceDenial`), which are never eligible. `names`: whether its venue's own text names
   *  a name whole ([[textNames]]). */
  def score(subject: ListingScoring.Subject, deniedByNode: TmdbId => Option[Denial], names: String => Boolean): Seq[Scored] = {
    counted()
    new ListingScoring(family, scoring, acceptance, subject, deniedByNode, names).scored
  }

  /** The TMDB film a TMDB-keyed feed links `node` to ([[FeedLinkOverrule.linked]]). */
  private[identity] def feedLinked(node: EvidenceNode): Option[(CatalogueId, TmdbId)] = links.linked(node)

  /** The film a TMDB-keyed feed links `node` to ([[feedLinked]]), unless the title's other sources overrule the link ([[overruled]]). */
  def standingFeedLink(node: EvidenceNode): Option[TmdbId] = feedLinked(node).filter(_ => overruled(node).isEmpty).map(_._2)

  /** `node`'s feed link, when the title's other sources overrule it ([[FeedLinkOverrule.overruled]]). */
  def overruled(node: EvidenceNode): Option[FeedLink] = links.overruled(node)

  /** `node`'s evidence as this scope reads it ([[FeedLinkOverrule.evidenceOf]]): its titles alone when its feed link is
   *  overruled, else its own. */
  def evidenceOf(node: EvidenceNode): Evidence = links.evidenceOf(node)

  /** Does the venue's own text of any of `nodes`' listings name `name` WHOLE ([[VenueNames.names]]) — none of a node
   *  whose evidence was overruled to its titles ([[evidenceOf]])? What [[CreditMeasures.creditedByText]] credits by. */
  private def textNames(nodes: Seq[EvidenceNode]): String => Boolean = {
    val texts = nodes.filter(overruled(_).isEmpty).flatMap(_.listings.map(_.names)).filter(_.nonEmpty).distinct
    if texts.isEmpty then _ => false else name => texts.exists(_.names(name))
  }

  /** What `node`'s own queries reached, as this scope reads its evidence ([[evidenceOf]]): an overruled link's node only
   *  what its titles' queries did — a search for the original title the feed copied is the link's own pull, restated. DE
   *  Cineamo's "Mira", linked to a record TMDB no longer holds, copied the original title "Last Signal", whose search
   *  ranked Kiselyov's 2022 film first and let IMDb's suggestion take it. Its pool stays the family's: a candidate the
   *  link alone reached is scored as any other the title names, with no rank. */
  private[identity] def reach(node: EvidenceNode): CandidateGeneration.Reach =
    if overruled(node).isEmpty then scoring.generation.reach(node.id)
    else reachMemo.getOrElseUpdate(node.id, scoring.generation.reachOf(CandidateQueries.of(node.evidence.titlesOnly)))
  private val reachMemo = mutable.HashMap.empty[NodeId, CandidateGeneration.Reach]

  /** The films a TMDB-keyed feed links `cluster`, read as ONE listing, to where the original title they carry is that
   *  feed's copy of a title the venue does not bill ([[FeedLinkOverrule.copyingLink]], [[FeedLink.copiesAnotherTitle]]: a
   *  copy spelling the billing names what the billing names) -- every node stating one copies so -- else none
   *  ([[ListingScoring.Subject.copiedFrom]]). A cluster's pooled score only: a node's own score, which keeps nodes
   *  apart or together, reads the copy as stated -- read as no title of another film there, DE "Das Ding mit Federn"'s
   *  copied "The Thing with Feathers" stopped holding Mal seh'n's "THE THING WITH FEATHERS" (kinoheld's page carrying
   *  the namesake short's credit) in its cluster, and that listing took the short alone. */
  private def copiedFrom(cluster: Seq[EvidenceNode]): Set[TmdbId] = {
    val stating = cluster.filter(node => evidenceOf(node).measured.originalTitle.nonEmpty)
    val copied  = stating.filter(node => FeedLink.copiesAnotherTitle(evidenceOf(node).measured)).map(links.copyingLink)
    if stating.nonEmpty && copied.size == stating.size && copied.forall(_.isDefined) then copied.flatten.map(_._2).toSet else Set.empty
  }

  /** Whose claim `node`'s facts are, for the sources backing a film ([[SourceReliability.claimOf]]). */
  private def sourceOf(node: EvidenceNode): String = SourceReliability.claimOf(node.first)

  private val memo = mutable.HashMap.empty[NodeId, Seq[Scored]]
  def of(node: EvidenceNode): Seq[Scored] = memo.getOrElseUpdate(node.id, scoreOf(node))
  private def scoreOf(node: EvidenceNode): Seq[Scored] = {
    val reached = reach(node)
    val soles   = soleResultsOf(evidenceOf(node).measured, reached)
    val subject = ListingScoring.Subject(evidenceOf(node).measured, node.venue, sourceOf(node), node.country,
      ranks = reached.search, walked = reached.walk, shared = sharedOf(node), suggested = reached.imdbOnly,
      directedBy = reached.directed, imdbTitles = reached.imdbTitled, linked = feedLinked(node).map(_._2).toSet)
    score(subject, id => denials.of(node, id), textNames(Seq(node))).map(placedByImdb(Seq(node)))
      .map(scored => if soles(scored.candidate.tmdbId) then scored.copy(soleResult = true) else scored)
      .map(scored => reached.imdbTitled.get(scored.candidate.tmdbId).fold(scored)(titles => scored.copy(imdbTitled = titles)))
  }

  /** The films that were the only result of one of `listing`'s title searches ([[Acceptance]]'s `sole-result`) — but for
   *  a billing naming no house, not of a search of its work beside a season ([[SearchMeasures.stageWorkQueries]]): those put
   *  the season's records in its pool for the broadcast join to tell apart by its days ([[agreement.Broadcast]]), and one
   *  record titled with that year is no answer to which house's staging a bare work is. UK Empire Halstead's "Carmen"
   *  [215′] and Riverside Woodbridge's "Carmen (2026)" screen the RBO 2026/27 relay on its day, 10 November 2026; "Carmen
   *  de Bizet 2026" found only Salzburg's festival Carmen, which they took. */
  private def soleResultsOf(listing: MeasuredListing, reached: CandidateGeneration.Reach): Set[TmdbId] =
    if RelayStage.searchedInItsSeason(listing) then reached.soleResults
    else {
      val seasonSearches = SearchMeasures.stageWorkQueries(listing).map(_.trim).toSet
      if seasonSearches.isEmpty then reached.soleResults else reached.soleResultsBeside(seasonSearches)
    }

  /** What `node` is taken by ALONE, with the rule ([[Acceptance.aloneNamed]]) — once per node for this scope's life:
   *  every round of `Families.grow` keeping the scope asks again, and so do the decisions, each node's trace for
   *  every title-linked sibling among them. */
  def takenAlone(node: EvidenceNode): Option[(Scored.Accepted, String)] = takenAloneMemo.getOrElseUpdate(node.id, acceptance.aloneNamed(of(node)))
  private val takenAloneMemo = mutable.HashMap.empty[NodeId, Option[(Scored.Accepted, String)]]
  /** The rule `node` took `film` by alone, if it took that film. */
  def acceptedBy(node: EvidenceNode, film: TmdbId): Option[String] = Acceptance.ruleTaking(takenAlone(node), film)

  /** Each film's place in IMDb's suggestions for the nodes' own titles — its best place, among the most suggested. */
  private def placedByImdb(nodes: Seq[EvidenceNode])(scored: Scored): Scored = {
    val lists = nodes.map(node => reach(node).imdbSuggested).filter(_.nonEmpty)
    val place = lists.flatMap(list => Option(list.indexOf(scored.candidate.tmdbId)).filter(_ >= 0).map(i => Scored.ImdbPlace(i + 1, list.size)))
    place.minByOption(_.place).fold(scored)(best => scored.copy(imdb = Some(best.copy(of = lists.map(_.size).maxOption.getOrElse(best.of)))))
  }

  /** The cluster's members read as ONE listing: the title most of its listings carry (the
   *  smaller node on a tie), the year most of them publish (a title's bracket or season stays the lead title's own measure), every director and country, the
   *  median runtime, the modal original title, and every candidate any of them named. The
   *  directors credited beside that year are only those of the members publishing it. */
  def pooled(cluster: Seq[EvidenceNode]): Seq[Scored] = pooledMemo.getOrElseUpdate(cluster.map(_.id), scorePooled(cluster))
  // Voting, the vote on a cluster's rest and the decisions each pool the same clusters again.
  private val pooledMemo = mutable.HashMap.empty[Seq[NodeId], Seq[Scored]]

  private def scorePooled(cluster: Seq[EvidenceNode]): Seq[Scored] =
    cluster.minByOption(node => (-node.weight, node.id)).fold[Seq[Scored]](Nil)(scoreLed(cluster, _))

  /** [[scorePooled]] of a cluster with its `lead`: the member whose title the pooled listing carries. */
  private def scoreLed(cluster: Seq[EvidenceNode], lead: EvidenceNode): Seq[Scored] = {
    val listing = pooledListing(cluster, lead)
    val reached = cluster.map(reach)
    val linked  = cluster.flatMap(node => feedLinked(node).map(_._2)).toSet
    val ranks = reached.flatMap(_.search).groupMapReduce(_._1)(_._2)(math.min)
    val subject = ListingScoring.Subject(listing, lead.venue, sourceOf(lead), lead.country,
      ranks = ranks, walked = reached.flatMap(_.walk).toSet, shared = cluster.flatMap(sharedOf).toSet,
      suggested = reached.flatMap(_.imdbOnly).toSet -- ranks.keySet, directedBy = reached.flatMap(_.directed).toSet,
      imdbTitles = reached.flatMap(_.imdbTitled).groupMapReduce(_._1)(_._2)(_ ++ _), linked = linked,
      copiedFrom = copiedFrom(cluster))
    score(subject, id => cluster.iterator.flatMap(denials.of(_, id)).nextOption(), textNames(cluster))
      .map(deniedByAMember(cluster))
      .map(placedByImdb(cluster))
      .map(scored => reached.flatMap(_.imdbTitled.getOrElse(scored.candidate.tmdbId, Set.empty)).toSet match {
        case titles if titles.nonEmpty => scored.copy(imdbTitled = titles)
        case _                         => scored
      })
  }

  /** The cluster read as one listing ([[pooled]]), under its `lead`'s titles. */
  private def pooledListing(cluster: Seq[EvidenceNode], lead: EvidenceNode): MeasuredListing = {
    import FamilyScope.modal
    val evidence = cluster.map(node => node -> evidenceOf(node))
    val runtimes = evidence.flatMap { case (node, stated) => stated.runtime.toSeq.flatMap(runtime => Seq.fill(node.weight)(runtime)) }.sorted
    val year     = modal(evidence.flatMap { case (node, stated) => stated.year.map(_ -> node.weight) })
    evidenceOf(lead).measured.copy(
      year          = year,
      yearCredits   = Some(evidence.collect { case (_, stated) if year.nonEmpty && stated.year == year => stated.directors }.flatten.distinct.sorted),
      originalTitle = modal(evidence.flatMap { case (node, stated) => stated.originalTitle.map(_ -> node.weight) }),
      directors     = evidence.flatMap(_._2.directors).distinct.sorted,
      runtime       = runtimes.lift(runtimes.size / 2),
      countries     = evidence.flatMap(_._2.countries).distinct.sorted,
      // a certificate rates one listing's screening of its film: the cluster read as one listing states none
      certificate   = None)
  }

  /** A pooled candidate a member's own evidence rules out is denied the cluster too. */
  private def deniedByAMember(cluster: Seq[EvidenceNode])(scored: Scored): Scored =
    if scored.denied || cluster.forall(node => !of(node).exists(other => other.candidate.tmdbId == scored.candidate.tmdbId && other.denied)) then scored
    else scored.copy(denial = acceptance.ablation.live(Some(Denial("a member's own evidence rules it out"))))
}

private[identity] object FamilyScope {
  /** The pool a scope reads: the TMDB films its members reached, or their fallback-source films. */
  enum PoolOf derives CanEqual { case Reached, Fallback }

  /** The value of the greatest summed weight, the smallest on a tie. */
  private def modal[A: Ordering](values: Seq[(A, Int)]): Option[A] =
    values.groupMapReduce(_._1)(_._2)(_ + _).toSeq.sortBy { case (value, weight) => (-weight, value) }.headOption.map(_._1)
}
