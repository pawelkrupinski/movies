package services.identity

import models.TmdbId

/**
 * The ONE place a must-link / cannot-link conflict is decided (docs/design/identity-resolver.md §3,
 * assumption A2).
 *
 * Input: a SET of nodes under a total order and a SET of constraints between them. Output: a
 * partition. The canonical rule:
 *
 *   1. CANNOT-LINK WINS. Two components are never united while any cannot-link joins them, so no
 *      component ever holds a cannot-linked pair (P3) — by construction, not by check. Nor while
 *      they hold two different FILMS: a node's film ([[solve]]'s `films`) is a cannot-link to
 *      every node of another film, drawn between the components rather than node by node — the
 *      caller draws its cannot-links only between nodes sharing a key, and must-links chain
 *      through nodes that do not ("Kumotry" and "Ścieżki życia" joined through a festival's
 *      spellings of both).
 *   2. Must-links are applied in TIERS (strongest evidence first), and within a tier in the order
 *      `(min node, max node)`.
 *   3. An AMBIGUOUS node is left alone for its tier and every weaker one: one whose must-links of this tier reach two
 *      components (as they stand at the START of the tier) that are cannot-linked to each other, or
 *      that hold different films. A
 *      bare "A Star Is Born" beside the 1954 and 2018 films is evidence for neither, and rule 2
 *      alone would hand it to whichever sorts first.
 *   4. Left alone means joined to neither side, not split from its own kind: ambiguous nodes that are no side of
 *      their ambiguity (hold no film, are cannot-linked to no component they reach) join EACH OTHER by their
 *      must-links, while every node of both components is such a node — the bare spellings of one title form one
 *      component that still takes neither side. Only where asked (`Together`: the resolve's FINAL partition,
 *      over the films the clusters voted): the partition a family VOTES over leaves each ambiguous node alone, so each
 *      votes on its own evidence and the grouping moves no take — a group voting on its pooled evidence took a film or
 *      none by how many of its spellings had arrived (UK "Romeo and Juliet" relays, PopulationMonotonicitySpec). PL "André Rieu. Pada śnieg!" (2026-11-12): three venues took the
 *      concert's record by its original title, Cinema City's 30 venues denied it, and every bare spelling at ~60 other
 *      venues reached both — each was left a component, and a web film, of its own.
 *
 * Why the partition is a function of the SET: `solve` reads its input only through sorts under a
 * total order of the elements themselves, so every presentation of one set produces the identical
 * sequences; every later step is a deterministic fold over them. Which root a union keeps only names
 * a component: no step reads it.
 *
 * [[Presentation.AsGiven]] exists only for the teeth tests: the same fold without the must-links' sort and
 * without tiers — "first wins". The order-independence properties must catch it.
 */
object ConstraintSolver {

  final case class Constraint[K](a: K, b: K, must: Boolean, tier: Int, reason: String)

  private[identity] enum Presentation derives CanEqual { case Canonical, AsGiven }

  /** Whether the bare spellings an ambiguity left alone are grouped (rule 4) or each left apart. */
  enum Ambiguous derives CanEqual { case Apart, Together }

  /** Components as sorted node lists, themselves sorted by their smallest node. `films`: the film
   *  each node already holds, if any — no component ever holds two. */
  def solve[K](nodes: Seq[K], constraints: Seq[Constraint[K]], films: Map[K, TmdbId] = Map.empty[K, TmdbId], ambiguous: Ambiguous = Ambiguous.Apart)
              (using ord: Ordering[K]): Seq[Seq[K]] =
    solveAs(nodes, constraints, Presentation.Canonical, films, ambiguous)

  /** Whether roots `ra` and `rb` may not join: a cannot-link between them, or two films. Read without an option per
   *  call — the solver asks it of every candidate union, and `get(..).exists` built a `Some` each time. */
  private[identity] def forbids(cannot: scala.collection.mutable.HashMap[Int, scala.collection.mutable.Set[Int]],
                                film: scala.collection.mutable.HashMap[Int, TmdbId], ra: Int, rb: Int): Boolean = {
    val apart = cannot.getOrElse[scala.collection.mutable.Set[Int] | Null](ra, null)
    ((apart ne null) && apart.contains(rb)) || (film.contains(ra) && film.contains(rb) && film(ra) != film(rb))
  }

  /** Whether any two of `roots` (a root with itself too) may not join ([[forbids]]): two of them holding different films,
   *  or one cannot-linked to another of them. Rule 3's ambiguity test, read in time linear in the roots: a bare title's
   *  node must-linked to every spelling of a family reaches hundreds of roots, and asking [[forbids]] of every PAIR of
   *  them was cubic in the family (a family of every kept spelling of a title, 2026-11-07: the solver 7 → 238 JFR
   *  samples of a UK resolve). The same answer as the pairwise one: a film pair differs exactly when two films are held,
   *  and a cannot-link pair is a root whose cannot-links meet the roots. */
  private[identity] def anyForbidden(roots: Set[Int], cannot: scala.collection.mutable.HashMap[Int, scala.collection.mutable.Set[Int]],
                                     film: scala.collection.mutable.HashMap[Int, TmdbId]): Boolean = {
    roots.iterator.flatMap(film.get).distinct.take(2).size > 1 || roots.exists { r =>
      val apart = cannot.getOrElse[scala.collection.mutable.Set[Int] | Null](r, null)
      (apart ne null) && apart.nonEmpty && (if apart.size < roots.size then apart.exists(roots) else roots.exists(apart.contains))
    }
  }

  private[identity] def solveAs[K](nodes: Seq[K], constraints: Seq[Constraint[K]], presentation: Presentation,
                                   films: Map[K, TmdbId] = Map.empty[K, TmdbId], ambiguous: Ambiguous = Ambiguous.Apart)
                                  (using ord: Ordering[K]): Seq[Seq[K]] = {
    val canonical   = presentation == Presentation.Canonical
    // sorted under either presentation: a node's rank names its component's root, which no partition reads; only the
    // order the must-links are applied in tells AsGiven from Canonical
    val sortedNodes = nodes.distinct.sorted
    val index       = sortedNodes.zipWithIndex.toMap
    val partition   = new Partition(sortedNodes.size,
      constraints.iterator.filterNot(_.must).map(c => (index(c.a), index(c.b))),
      sortedNodes.indices.flatMap(i => films.get(sortedNodes(i)).map(i -> _)))
    val must = mustLinks(constraints, index)
    if !canonical then must.foreach { case (_, a, b) => partition.join(a, b) }
    else {
      val tiers = new TieredJoins(partition, ambiguous)
      must.distinct.sorted.groupBy(_._1).toSeq.sortBy(_._1).foreach { case (_, tierEdges) => tiers.joinTier(tierEdges.sorted) }
    }
    sortedNodes.indices.groupBy(partition.find).values.toSeq
      .map(_.map(sortedNodes).sorted)
      .sortBy(_.headOption)
  }

  /** The must-links as `(tier, smaller rank, larger rank)`, a node's link to itself dropped. */
  private def mustLinks[K](constraints: Seq[Constraint[K]], index: Map[K, Int]): Seq[(Int, Int, Int)] =
    constraints.filter(_.must).map { c =>
      val (a, b) = (index(c.a), index(c.b))
      (c.tier, math.min(a, b), math.max(a, b))
    }.filter { case (_, a, b) => a != b }

  /** The partition being built: a union-find over the nodes' ranks that keeps, for each ROOT, its cannot-links and its
   *  film through every union (rule 1). */
  private final class Partition(val size: Int, cannotLinks: Iterator[(Int, Int)], films: Iterable[(Int, TmdbId)]) {
    private val parent = Array.tabulate(size)(identity)
    val cannot         = scala.collection.mutable.HashMap.empty[Int, scala.collection.mutable.Set[Int]]
    val film           = scala.collection.mutable.HashMap.from(films)
    cannotLinks.foreach { case (a, b) => if a != b then { cannotOf(a) += b; cannotOf(b) += a } }

    private def cannotOf(r: Int) = cannot.getOrElseUpdate(r, scala.collection.mutable.Set.empty[Int])

    @scala.annotation.tailrec def find(i: Int): Int =
      if parent(i) == i then i else { parent(i) = parent(parent(i)); find(parent(i)) }

    /** `rb`'s component into `ra`'s, `ra` its root: which root survives names the component and nothing else. */
    private def union(keep: Int, gone: Int): Unit = {
      parent(gone) = keep
      film.remove(gone).foreach(f => film(keep) = f)
      cannot.remove(gone).foreach { gs =>
        gs.foreach { r => cannot.get(r).foreach { s => s -= gone; s += keep } }
        cannotOf(keep) ++= gs
      }
    }

    def join(a: Int, b: Int): Unit = {
      val (ra, rb) = (find(a), find(b))
      if ra != rb && !ConstraintSolver.forbids(cannot, film, ra, rb) then union(ra, rb)
    }

    /** Whether `node` is a side of an ambiguity reaching `roots`: it holds a film, or is cannot-linked to one of them. */
    def sideOf(node: Int, roots: Set[Int]): Boolean = film.contains(find(node)) || cannot.get(find(node)).exists(_.exists(roots))
  }

  /** Rules 2 to 4 over the tiers, strongest first: each tier's must-links joined but an ambiguous node's, the ambiguity
   *  kept through the weaker tiers -- a node a stronger tier found ambiguous is not settled by weaker evidence. */
  private final class TieredJoins(partition: Partition, bare: Ambiguous) {
    private val ambiguous = scala.collection.mutable.Set.empty[Int]
    private val sides     = scala.collection.mutable.Set.empty[Int]

    def joinTier(edges: Seq[(Int, Int, Int)]): Unit = {
      markAmbiguous(edges)
      edges.foreach { case (_, a, b) => if !ambiguous(a) && !ambiguous(b) then partition.join(a, b) }
      if bare == Ambiguous.Together then joinBare(edges)
    }

    /** Rule 3, judged against the components as they stand at the START of the tier. */
    private def markAmbiguous(edges: Seq[(Int, Int, Int)]): Unit = {
      import partition.find
      val reach = scala.collection.mutable.HashMap.empty[Int, Set[Int]]
      edges.foreach { case (_, a, b) =>
        reach(a) = reach.getOrElse(a, Set(find(a))) + find(b)
        reach(b) = reach.getOrElse(b, Set(find(b))) + find(a)
      }
      val ambiguousNow = reach.collect { case (node, roots) if ConstraintSolver.anyForbidden(roots, partition.cannot, partition.film) => node -> roots }
      ambiguous ++= ambiguousNow.keys
      sides ++= ambiguousNow.collect { case (node, roots) if partition.sideOf(node, roots) => node }
    }

    /** Rule 4: ambiguous nodes that are no side join each other, in components holding no other node. */
    private def joinBare(edges: Seq[(Int, Int, Int)]): Unit = {
      import partition.find
      val mixed = scala.collection.mutable.Set.from((0 until partition.size).iterator.filterNot(bare).map(find))
      // a node that is no bare one is in `mixed`, its component never joined here: so both ends are bare ones
      edges.foreach { case (_, a, b) => if !mixed(find(a)) && !mixed(find(b)) then partition.join(a, b) }
    }

    private def bare(node: Int) = ambiguous(node) && !sides(node)
  }
}
