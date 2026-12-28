package services.identity

import models.TmdbId
import scala.annotation.tailrec

import services.identity.measures.IdentityMeasures.ListingFilm
import services.identity.measures.Scored.Accepted
import services.identity.measures.{Evidence, EvidenceNode, IdentityMeasures, Scored}
import services.identity.vocabulary.{Denial, FamilyClosure, NodeId}
import services.titles.TitleForms

/** The FAMILIES: the closure over title keys and the films members accept, grown until stable —
 *  a node matching a film another family's listings match joins that family, and its pool. Each
 *  round scores every family ([[FamilyScope]]) and takes what each node accepts ALONE
 *  ([[Acceptance.aloneNamed]]), unless a title-linked sibling denies it ([[withoutSiblingDenials]]).
 *  `blocking` is `TitleOnly` for the teeth tests' `Mutation.NarrowFamilies`: families by sanitised title only, never grown. */
private[identity] final class Families(scoring: CandidateScoring, acceptance: Acceptance, links: TitleLinks,
                                       normalizer: TitleForms, blocking: Families.Blocking) {
  import scoring.{evidenceDenies, houses}
  import scoring.generation.{candidateOf, nodeById, nodes}

  val pinnedFilm: Map[NodeId, TmdbId] = nodes.flatMap(node => scoring.pinnedFilm(node).map(node.id -> _)).toMap

  /** A node's block keys: its title keys and the films `ids` holds it matched. */
  private def keysOf(node: EvidenceNode, ids: Map[NodeId, Set[TmdbId]]): Set[String] =
    links.titleKeys(node) ++ ids.getOrElse(node.id, Set.empty[TmdbId]).map(filmId => s"id:${filmId}")

  private def familiesOf(ids: Map[NodeId, Set[TmdbId]]): Map[NodeId, Int] =
    FamilyClosure.families(nodes.map(node => node.id -> (
      if blocking == Families.Blocking.TitleOnly then Set("t:" + normalizer.sanitize(node.evidence.cleanTitle)) else keysOf(node, ids))).toMap)

  /** A node's ALONE acceptance, withdrawn when a title-linked sibling that accepted nothing itself
   *  DENIES the film: a bare "Samson i Dalila" beside the same venue family's "…: live in hd
   *  2026/27" has no evidence of its own against DeMille's 1949 film, but its sibling's season
   *  is — or a sibling that took the film the node's title names more closely ([[deniedBySibling]]).
   *  The node then goes to the group vote with its siblings, where every member's denial holds. Each node so withdrawn,
   *  with its take, the sibling and the denial ([[withdrawals]]). */
  private def withdrawnBySiblings(scope: FamilyScope, alone: Map[NodeId, Accepted]): Map[NodeId, Families.Withdrawn] =
    alone.flatMap { case (id, (best, _)) =>
      deniedBySibling(nodeById(id), scope.members, scope, best, alone.get(_).map(_._1)).map { case (sibling, denial) =>
        id -> Families.Withdrawn(best, sibling, denial)
      }
    }

  /** The title-linked sibling, itself taken by no rule alone, whose own evidence denies `best`'s film — and its denial:
   *  why a node's own match is withdrawn ([[withoutSiblingDenials]]), which the node's trace says. A denial by the
   *  probability cut alone ([[Scored.deniedByCutOnly]]) — the sibling's title and facts reading low, no rule — withdraws
   *  it only when the sibling compared a fact the node did not publish: the year a yearless listing lacks, a director
   *  beside a bare title. When the node published every fact the sibling did, its own reading of them is the answer:
   *  UK "Fallen Angels by Noel Coward" (×95), the 2026 recording by its credited screen director and its runtime, lost
   *  it to the "…by Noël Coward" spelling crediting only the stage director at a longer runtime.
   *
   *  A node whose own title names the record's production — its house by its banner and its season
   *  ([[Scored.seasonProduction]] and [[StageRelays.billsItsHouse]]), or its relay's record of its house, work and
   *  season ([[RelayStage.particularRecordOf]]: US "MetOpera: Carmen (2009)" beside Lark Theater's "MetOpera: Carmen (2023-24)") —
   *  is withdrawn by no sibling: one house stages a work once a season, so a sibling's denial (another season, another
   *  house, other credits) says the sibling is another production, never that the node is. And a node whose banner alone bills the record under its house
   *  ([[Scored.houseProduction]]) is withdrawn by no sibling denying the record as ANOTHER house's season production
   *  ([[ListingDenials.AnotherHousesSeason]]): that denial is about the sibling's banner, not the work — two houses'
   *  stagings are two productions, and a banner wrongly learned as another house denies nothing. UK, run 38355584482:
   *  Flicks' "RBO Cinema Season 2026-27: Macbeth" ×34 (RBO's cinema season relays the Met) withdrew Savoy's "The
   *  Metropolitan Opera: Macbeth" ×6 from the Met's 2026/27 record, and its Fanciulla billing (the original title Vue's
   *  feed carries) withdrew Vue's "MET Opera 2026-27: La Fanciulla Del West" ×81 from the Met's 2026/27 Fanciulla.
   *
   *  Nor does a sibling whose page reads as REUSED ([[readsAsReused]]: another record's original title and director copied
   *  onto it) withdraw anyone: its facts are that record's, so they deny for itself only. A function of the sibling alone,
   *  so a family's take no longer hangs on whether a feed-linked billing has arrived to cut it off (the reused-page
   *  cannot-link, [[ConstraintEdges]]): DE Abaton's bare "De Gaulle Zeit des Widerstands" took Baudry's film alone, lost it
   *  when Bambi's billing on kinoheld's page of Schauder's "Vater, Sohn und der Preis des Widerstands" arrived, and took it
   *  back once Kino im E-Werk's Cineamo link did (the family explorer, recording 573).
   *
   *  A sibling a rule took alone (`takenAlone`: its own take) withdraws nothing — its denial says it is another film, not
   *  that the node is — unless the film it took is one the node's own title names exactly while the node's take reads its
   *  title otherwise (another country's title, the original one) and no other venue's listing corroborates that take,
   *  and its denial compared a fact the node did not publish. The node's title then names the sibling's film no less
   *  than its own take, and nothing singles that take out: DE CinemaxX's bare "Titans" ×3 took "Remember the Titans"
   *  (2000), whose Danish title it is, beside CinemaxX Essen's "Titans" crediting the 2026 Malayalam film's director —
   *  and back whenever no untaken sibling denied it (recording 573; the drift replay's seed-1 flip of convergence
   *  #2375). A corroborated take stands: Werkstattkino's bare "CAMOUFLAGE" keeps the 2026 "Камуфляж", which four venues
   *  bill, beside Kino Krokodil's "Camouflage" [2016] crediting Imge Özbilge. So does a take of the film the node's own
   *  feed links, its link standing ([[FamilyScope.overruled]]): DE Metro-Kino im Schloßhof's 96′ "Billie", which
   *  Cineamo links to the 2020 Billie Holiday documentary, beside Hansa Kino's "Billie" crediting Sheri Hagen's 2026
   *  film (recording 573).
   *
   *  Nor does a sibling's denial that the film is the WORK its billing names, one a credit overrules
   *  ([[Denial.Kind.NotTheWork]] `creditOverrules`: a screen namesake of its stage house's work), withdraw a node crediting
   *  the film's director: the rule spares the node's own billing so, and a sibling crediting nobody says nothing of its
   *  credit. UK red 629 (seed 42, recording 573): Keswick Alhambra's "Scottish Ballet: These Violent Delights" {Christopher
   *  Hampson, Oscar Sansom} [95′] lost the ballet's 2026 record whenever Kiln Kilburn's uncredited billing of it arrived —
   *  the pair then voted together, Vetoed, its pooled runtime off the record's — and took it back once a third billing's
   *  facts carried the pair: a take hanging on the arrival order. */
  def deniedBySibling(node: EvidenceNode, members: Seq[EvidenceNode], scope: FamilyScope, best: Scored,
                      takenAlone: NodeId => Option[Scored]): Option[(EvidenceNode, Denial)] =
    if Authority.sparesEvery(best) then None
    else {
      val withdrawal = new Withdrawal(node, scope, best)
      members.iterator.filter(_.id != node.id)
        .flatMap { sibling =>
          val taken = takenAlone(sibling.id)
          // the title link last: a sibling taken alone almost never may withdraw, and a family can hold thousands of them
          if !taken.forall(withdrawal.namedCloser) || !links.titleLinked(node, sibling) || readsAsReusedIn(scope, sibling) then None
          else scope.of(sibling).find(other => other.candidate.tmdbId == best.candidate.tmdbId && other.denied &&
            withdrawal.withdraws(sibling, other, Families.Taking.of(taken))).flatMap(_.denial).map(sibling -> _)
        }
        .nextOption()
    }

  /** Whether a sibling's denial withdraws `node`'s own take `best` ([[deniedBySibling]]). */
  private final class Withdrawal(node: EvidenceNode, scope: FamilyScope, best: Scored) {
    private lazy val ownFacts = IdentityMeasures.comparedFacts(ListingFilm, best.measures).keySet
    private def comparedUnpublished(denial: Scored) =
      (IdentityMeasures.comparedFacts(ListingFilm, denial.measures).keySet -- ownFacts).nonEmpty
    /** The provenance table's withdrawal rows (Authority.withdraws): the sibling's provenance may, and the node's own
     *  statement does not answer the denial; then a weak denial (the cut alone, or a sibling's own take) only by a fact
     *  the node did not publish. */
    def withdraws(sibling: EvidenceNode, denial: Scored, taking: Families.Taking): Boolean =
      Authority.withdraws(sibling, denial, best) && (!(denial.deniedByCutOnly || taking == Families.Taking.Taken) || comparedUnpublished(denial))
    // the node's take read by another title, corroborated by no other venue nor linked by its own feed: only then may a
    // sibling taken alone withdraw it
    private lazy val readOtherwise = !best.category("title").contains("exact") && best.number("venues.corroborating").forall(_ <= 0) &&
      !scope.standingFeedLink(node).contains(best.candidate.tmdbId)
    def namedCloser(taken: Scored): Boolean = readOtherwise && taken.candidate.tmdbId != best.candidate.tmdbId &&
      scope.of(node).exists(own => own.candidate.tmdbId == taken.candidate.tmdbId && own.category("title").contains("exact"))
  }

  /** How many listings every scope of every round scored ([[Resolution.scorings]]) — counted, not
   *  read off the scopes, so a round's replaced scopes and their scores are not kept alive. */
  private var listingsScored = 0
  def scorings: Int = listingsScored
  /** How many listing-film title relations the scopes read rather than shared ([[Resolution.titleRelations]]). */
  private var relationsRead = 0
  def titleRelations: Int = relationsRead

  private final case class Round(matchedIds: Map[NodeId, Set[TmdbId]], familyOf: Map[NodeId, Int],
                                 scopes: Map[Int, FamilyScope], bestOf: Map[NodeId, Accepted], withdrawals: Map[NodeId, Families.Withdrawn])

  /** Each round scores every family, but a family the last round left as it was scores as it did:
   *  its scope (and the node scores it memoises) is kept, keyed by its members. Only the families a
   *  round merged are scored again. */
  @tailrec private def grow(matchedIds: Map[NodeId, Set[TmdbId]], familyOf: Map[NodeId, Int],
                            scored: Map[Seq[NodeId], FamilyScope] = Map.empty): Round = {
    val grouped = nodes.groupBy(node => familyOf(node.id))
    val scopes = grouped.map { case (family, members) =>
      val sorted = members.sortBy(_.id)
      family -> scored.getOrElse(sorted.map(_.id), new FamilyScope(sorted, scoring, acceptance, () => listingsScored += 1, () => relationsRead += 1))
    }
    val judged = grouped.toSeq.map { case (family, members) =>
      val scope = scopes(family)
      val alone = members.flatMap(node => scope.takenAlone(node).map(taken => node.id -> taken._1)).toMap
      val withdrawn = withdrawnBySiblings(scope, alone)
      (alone -- withdrawn.keys, withdrawn)
    }
    val bestOf      = judged.flatMap(_._1).toMap
    val withdrawals = judged.flatMap(_._2).toMap
    val grown = nodes.map(node => node.id -> (matchedIds.getOrElse(node.id, Set.empty[TmdbId]) ++ bestOf.get(node.id).map(_._1.candidate.tmdbId) ++
      pinnedFilm.get(node.id))).toMap
    if grown == matchedIds || blocking == Families.Blocking.TitleOnly then Round(grown, familyOf, scopes, bestOf, withdrawals)
    else {
      // the films taken merged no families: the next round would score the very same scopes (kept by their members)
      // to the very same takes, so this one is already stable (6,004 of the five captures' 6,005 resolves end here)
      val regrouped = familiesOf(grown)
      if regrouped == familyOf then Round(grown, familyOf, scopes, bestOf, withdrawals)
      else grow(grown, regrouped, scopes.values.map(scope => scope.members.map(_.id) -> scope).toMap)
    }
  }
  private val round = grow(Map.empty, familiesOf(Map.empty))

  /** Each node's family. */
  val familyOf: Map[NodeId, Int] = round.familyOf
  /** Each family's scoring. */
  val scopes: Map[Int, FamilyScope] = round.scopes
  /** What each node accepted alone, in the final round. */
  val bestOf: Map[NodeId, Accepted] = round.bestOf
  /** Each node whose alone acceptance a sibling's denial withdrew in the final round ([[withdrawnBySiblings]]). */
  val withdrawals: Map[NodeId, Families.Withdrawn] = round.withdrawals
  /** Each node's block keys: its title keys and the films its family's round matched. */
  val blockKeysOf: Map[NodeId, Set[String]] =
    nodes.map(node => node.id -> keysOf(node, round.matchedIds)).toMap

  def scopeOf(node: EvidenceNode): FamilyScope = scopes(familyOf(node.id))
  /** `node`'s candidates as its family's scope scored them, best first ([[FamilyScope.of]]). */
  def scoredOf(node: EvidenceNode): Seq[Scored] = scopeOf(node).of(node)
  /** `node`'s evidence as its family's scope reads it ([[FamilyScope.evidenceOf]]): its titles alone when its feed link is
   *  overruled, else its own. */
  def evidenceOf(node: EvidenceNode): Evidence = scopeOf(node).evidenceOf(node)

  /** Does `node`'s page read as REUSED ([[Acceptance.copiedBeyondItsBilling]]): a record its copied original title and the
   *  director it credits name stands in its pool, though its billing says more than that record's titles? Its facts are
   *  then the record's, copied onto the page, not its billing's film's. */
  def readsAsReused(node: EvidenceNode): Boolean = readsAsReusedIn(scopeOf(node), node)
  private def readsAsReusedIn(scope: FamilyScope, node: EvidenceNode): Boolean = scope.of(node).exists(acceptance.copiedBeyondItsBilling)

  /** Does `n`'s evidence deny `film` — scored, or, for a film it has no evidence path to, its own
   *  evidence against the film's record? */
  def denies(node: EvidenceNode, film: TmdbId): Boolean =
    scoredOf(node).find(_.candidate.tmdbId == film).fold(scoring.pinDenies(node, film) || {
      candidateOf(film).exists { candidate =>
        val stated = evidenceOf(node).measured
        evidenceDenies(stated, candidate.film, IdentityMeasures.listingFilm(stated, candidate.film, None, 0, 0, houses, scopeOf(node).family.qualifiers,
          node.country), node.country)
      }
    })(_.denied)
}

private[identity] object Families {
  /** What blocks nodes into families: their links and matched films, or (a mutation of the teeth tests) the sanitised title alone. */
  enum Blocking derives CanEqual { case ByLinks, TitleOnly }
  /** A node's alone acceptance `best`, withdrawn by `sibling`'s `denial` ([[Families.deniedBySibling]]). */
  final case class Withdrawn(best: Scored, sibling: EvidenceNode, denial: Denial)
  /** Whether a sibling was taken alone by a film. */
  enum Taking derives CanEqual { case Taken, Untaken }
  object Taking {
    def of(taken: Option[?]): Taking = if taken.isDefined then Taken else Untaken
  }
}
