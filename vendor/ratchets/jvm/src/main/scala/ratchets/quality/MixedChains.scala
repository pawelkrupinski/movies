package ratchets.quality

/** THE CALL-CHAIN RULE the `clock-reads` and `repeat-reads` measures share (MixedMethods): the reads a method makes
  * itself and through every method it calls, one row at the chain's root when they weigh 2 or more (entry points
  * sharing the callee that makes them all: one row, at that callee). A task handed to
  * a scheduler and a request handler are units of work of their own.
  */
object MixedChains {

  /** One read of a chain: where (`id`, a source line or a callee's IO call) and of what (`source`: the clock, or a
    * read's entry). The site it was read at rides in a second parameter list: which operands it read tells two reads of
    * one entry apart ([[repeatWeight]]), and is no part of a read's identity.
    */
  final private[quality] case class Leaf(id: String, source: String)(val site: MixedSite) derives CanEqual

  /** A node's own reads and its callees: the reads a method makes itself (a leaf per site line) or through a callee
    * with no site of its own (a by-name body a constructor keeps: a leaf per callee and IO call), and the methods whose
    * reads it reaches; `calls` each of those with the call site reaching it (where in the node's code it is called).
    */
  final private case class Chain(leaves: Set[Leaf], callees: Set[String], calls: Seq[(MixedSite, Set[String])])

  /** Two reads of a chain one run may make both of ([[ChainRule]]'s `weight` is handed it). */
  private[quality] type Together = (Leaf, Leaf) => Boolean

  /** The `owner#name` of a class file method without the lambda suffix (`run$$anonfun$1` is `run`'s own code). */
  private[quality] def lambdaless(method: String): String = {
    val at = method.indexOf("$$anonfun$")
    (if (at < 0) method else method.substring(0, at)).stripSuffix("()")
  }

  /** A task's own unit of work: its key is the defining method's and this. */
  private val TaskSuffix = "#task"

  /** A site's `task` naming the request handler it runs in (project/MixedEffects.scala, `requestOf`):
    * `request:<owner#lambda>`.
    */
  private val RequestPrefix = "request:"

  /** A site's `task` when its call only builds a route: the interpreter's per-request reads are none of its chain. */
  val Serving: String = "serving"

  /** A request handler's own unit of work, inside the member defining it: the member's key, this, the handler. */
  private val RequestSuffix = "#request:"

  /** The member key a chain node's row is written under: a request handler's unit is its defining member's. */
  private def memberOf(key: String): String = key.indexOf(RequestSuffix) match {
    case -1 => key
    case at => key.substring(0, at)
  }

  /** A call chain's root past its limit: its key, its weight (the row's value) and the reads it reaches, each with the
    * frame (a method's key) making it -- what bin/ratchet-explain lists.
    */
  final case class ChainRoot(key: String, weight: Int, reads: Seq[(String, MixedSite)]) {
    def row: (String, Int) = key -> weight
  }

  /** The chain rule: the roots of the call chains whose reads weigh 2 or more, with the weight. A read through a callee
    * with no site of its own is one per source line when `byLine` (two calls of one port are two fetches), else one per
    * callee.
    *
    * A chain's CALL GRAPH is built from every site, picked or not: a call of a method holding effect sites of its own
    * reaches that method's unit, and so every read the unit makes, whatever IO the site's one recorded path happens to
    * end in. That path is ONE of the callee's paths to IO, picked by the order the effect index met the methods in (a
    * hash order of their names, project/MixedEffects.scala `reaching`): edges from the picked sites alone made which
    * reads a chain reaches -- and so its row -- move when a class was only renamed (2026-12-25: a service's call
    * recorded through its write left its read out of the caller's chain; renamed, through its read, put it in).
    */
  def chainRoots(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      rule: ChainRule): Seq[ChainRoot] =
    rootsOf(chainsOf(readsOf(measured, sites, rule), unitsOf(measured, sites, rule), rule, calleeUnit(measured)), rule.weight)

  /** How a chain rule picks and weighs reads: `picked` the sites that count, `source` the source a read is of,
    * `perLine` what makes two sites one read, `weight` a chain's reads' weight -- handed which two of them one run may
    * make both of ([[Together]]) --, `byLine` whether a read through a
    * callee with no site of its own is one per source line (else per callee), `tasks` whether a task's body is a unit
    * of its own.
    */
  final case class ChainRule(
      picked: MixedSite => Boolean,
      source: MixedSite => String,
      perLine: MixedSite => Any,
      weight: (Set[Leaf], Together) => Int,
      byLine: Boolean,
      tasks: Boolean)

  /** The picked reads, one per line, each with the key of the unit of work (method, task or request) holding it. */
  private def readsOf(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      rule: ChainRule): Seq[(MixedSite, String)] =
    sites
      .groupBy(rule.perLine)
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .filter(rule.picked)
      .flatMap(site => unitOf(measured, site, rule))

  /** Every site, picked or not, with the key of the unit of work holding it: the call graph's edges. */
  private def unitsOf(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      rule: ChainRule): Seq[(MixedSite, String)] =
    sites.flatMap(site => unitOf(measured, site, rule))

  /** A site with the key of the unit of work holding it (none in a composition root's `main`). */
  private def unitOf(
      measured: Map[String, Seq[QualityReport.Measured]],
      site: MixedSite,
      rule: ChainRule): Option[(MixedSite, String)] =
    holding(measured, site).filter(_.method.name != "main").map(m => site -> unitKey(m.key, site, rule.tasks))

  /** The innermost measured method whose lines hold `site`. */
  def holding(measured: Map[String, Seq[QualityReport.Measured]], site: MixedSite): Option[QualityReport.Measured] =
    holdingAt(measured, site.path, site.line)

  private def holdingAt(measured: Map[String, Seq[QualityReport.Measured]], path: String, line: Int): Option[QualityReport.Measured] =
    measured
      .getOrElse(path, Nil)
      .filter(m => m.method.startLine <= line && line <= m.method.endLine)
      .minByOption(_.method.lines)

  /** The key of the overload a site's call runs (its `callee`, `path:line`), when the called name has two or more:
    * `Some(None)` for one no measured method holds (it makes no call, so it holds no reads), `None` for a name with one.
    */
  private def calleeUnit(measured: Map[String, Seq[QualityReport.Measured]])(site: MixedSite): Option[Option[String]] =
    site.callee.lastIndexOf(':') match {
      case -1 => None
      case at =>
        val line = site.callee.substring(at + 1).toIntOption.getOrElse(0)
        Some(holdingAt(measured, site.callee.substring(0, at), line).map(_.key))
    }

  /** Each unit's own reads (from the picked `reads`) and callees (from every site's call, `calls`). */
  private def chainsOf(
      reads: Seq[(MixedSite, String)],
      calls: Seq[(MixedSite, String)],
      rule: ChainRule,
      overload: MixedSite => Option[Option[String]]): Map[String, Chain] = {
    val holders = holdersOf(calls)
    val readers = holdersOf(reads)
    val readSteps = stepsOf(reads)
    // a read made on a source line of its own method: one leaf, whoever reaches it
    val direct: Map[String, Set[Leaf]] =
      readSteps.map { case (key, ss) =>
        key -> ss.collect { case (site, Seq(_)) => Leaf(s"$key@${site.line}", rule.source(site))(site) }.toSet
      }
    stepsOf(calls).map { case (key, ss) =>
      val own = readSteps.getOrElse(key, Nil)
      val called = ss.map { case (site, path) => site -> calleesAt(site, path, holders, overload) }.filter(_._2.nonEmpty)
      key -> Chain(
        direct.getOrElse(key, Set.empty) ++ leavesThroughCallees(key, own, holders, readers, direct, rule),
        called.flatMap(_._2).toSet,
        called)
    }
  }

  /** Each unit's sites, each with its path's steps. */
  private def stepsOf(sites: Seq[(MixedSite, String)]): Map[String, Seq[(MixedSite, Seq[String])]] =
    sites.groupBy(_._2).map { case (key, rs) =>
      key -> rs.map { case (site, _) => site -> site.reaches.split(" -> ").map(_.stripSuffix("()")).toSeq }
    }

  /** The units each method's reads belong to. A task's body is no callee of its definer: it runs later, as a unit of
    * its own; nor is a request handler's.
    */
  private def holdersOf(reads: Seq[(MixedSite, String)]): Map[String, Set[String]] =
    reads
      .filterNot(r => r._2.endsWith(TaskSuffix) || r._2.contains(RequestSuffix))
      .groupBy(r => lambdaless(r._1.method))
      .map { case (method, rs) =>
        method -> rs.map(_._2).toSet
      }

  /** The leaves a unit reads through a callee holding no effect sites of its own (an adapter's method). A clock read's path through a method
    * holding reads of its own ends in one of them: that read is the leaf, never a second one named by the call (a
    * source fetched on two call lines is two fetches, so byLine keeps a leaf a call line).
    */
  private def leavesThroughCallees(
      key: String,
      steps: Seq[(MixedSite, Seq[String])],
      holders: Map[String, Set[String]],
      readers: Map[String, Set[String]],
      direct: Map[String, Set[Leaf]],
      rule: ChainRule): Set[Leaf] =
    steps.collect {
      case (site, path @ Seq(callee, rest @ _*))
          if rest.nonEmpty && site.dispatch == MixedSite.Dispatch.Single && !holders.contains(lambdaless(callee)) =>
        readThrough(path, readers, direct, rule.byLine).getOrElse(
          Set(
            Leaf(
              if (rule.byLine) s"$key@${site.line}" else s"$callee>${rest.lastOption.getOrElse("")}",
              rule.source(site))(site)))
    }.flatten.toSet

  /** The units a unit's calls reach through callees that hold effect sites of their own. A call of the calling method's
    * own lambda (a task's boxing bridge running the callback it wraps) is none: the lambda's reads are its own lines',
    * already the method's, and linking a task to its definer would charge the definer's other reads to the task.
    *
    * A call reaches ONE method: of two overloads of a name (`round()`, `round(step)`: one class file name, two measured
    * methods) the one its descriptor names (`overload`), never its namesake's reads. A call dispatching among two or more
    * production implementations (`Polymorphic`: a port or a type parameter bound by one) reaches none of them: its path
    * follows one implementation, picked by the effect index, and the caller's receiver -- chosen where it was built --
    * may be any other (2026-12-25: one codec of a generic store stamping rows put a clock read in every chain calling
    * the store). A port with one production implementation runs it, and reaches its reads.
    */
  private def calleesAt(
      site: MixedSite,
      path: Seq[String],
      holders: Map[String, Set[String]],
      overload: MixedSite => Option[Option[String]]): Set[String] =
    path match {
      case Seq(callee, _*)
          if site.dispatch == MixedSite.Dispatch.Single && holders.contains(lambdaless(callee)) &&
            lambdaless(callee) != lambdaless(site.method) =>
        val units = holders(lambdaless(callee))
        overload(site).fold(units)(called => units.filter(called.contains))
      case _ => Set.empty
    }

  private def readThrough(
      path: Seq[String],
      holders: Map[String, Set[String]],
      direct: Map[String, Set[Leaf]],
      byLine: Boolean): Option[Set[Leaf]] =
    if (byLine) None
    else path.init.reverseIterator.map(lambdaless).find(holders.contains).map(holders(_).flatMap(direct.getOrElse(_, Set.empty)))

  /** The methods a method's chain reaches (itself included) and the reads on them. */
  private def reached(chains: Map[String, Chain], root: String): (Set[String], Set[Leaf]) = {
    var seen = Set(root)
    var frontier = Seq(root)
    while (frontier.nonEmpty) {
      frontier = frontier.flatMap(chains(_).callees).filterNot(seen).distinct
      seen ++= frontier
    }
    seen -> seen.flatMap(chains(_).leaves)
  }

  /** A node's STEPS: its code's places reaching reads, each a class file method's source line, where it sits in the
    * method's branches (MixedSite's `branches`), and what the line reaches -- each read made on it, and each callee it
    * calls (reaching that callee's chain).
    */
  final private case class Step(branches: Seq[MixedSite.Branch], reaches: Seq[Set[Leaf]])

  private def stepsIn(chain: Chain, reach: String => Set[Leaf]): Seq[Step] = {
    val leaves = chain.leaves.toSeq.map(l => (l.site.method, l.site.line) -> (l.site, Left(l)))
    val calls = chain.calls.flatMap { case (site, units) => units.toSeq.map(u => (site.method, site.line) -> (site, Right(u))) }
    (leaves ++ calls).groupMap(_._1)(_._2).toSeq.map { case ((method, line), parts) =>
      val branches = parts.map(_._1.branches).distinct match {
        case Seq(one) => one
        case _        => Seq(MixedSite.Branch(method, line, Set.empty)) // two sites disagreeing: no line kept apart
      }
      Step(branches, parts.map(_._2.fold(Set(_), reach)))
    }
  }

  /** Whether one run of a method can execute both steps: unless, in the innermost method both are in (their own, or one
    * building the lambda each is in), they sit on two lines its control-flow graph keeps apart (the arms of one `match`,
    * an `if`'s two sides), or in two lambdas one combinator call runs at most one of (an `Either.fold`'s two sides,
    * `ClassReferences.Alternatives`). A lambda built in one arm runs only in a run that took that arm; two lambdas
    * handed to any other call (`map` then `flatMap`), or to two calls, are together.
    */
  private def together(a: Step, b: Step): Boolean = {
    val common = for {
      x <- a.branches.iterator
      y <- b.branches.find(_.method == x.method)
    } yield (x, y)
    common.nextOption().forall { case (x, y) => !x.excludes(y) }
  }

  /** The pairs of reads (of one source) ONE RUN of a node may make both of, the node's own part: reads reached through two
    * of its steps one run executes both of ([[together]]), or through two calls on one line; the pairs a callee's run
    * makes both of are the callee's own part. Reads reached through two arms of a `match` are none.
    */
  private def pairsOf(chain: Chain, reach: String => Set[Leaf]): Set[(Leaf, Leaf)] = {
    val steps = stepsIn(chain, reach)
    def paired(a: Set[Leaf], b: Set[Leaf]): Set[(Leaf, Leaf)] = {
      val bySource = b.groupBy(_.source)
      for { x <- a; y <- bySource.getOrElse(x.source, Set.empty) if x != y } yield (x, y)
    }
    val reachedBy = steps.map(_.reaches.flatten.toSet)
    val acrossSteps = for {
      i <- steps.indices
      j <- steps.indices if i < j && together(steps(i), steps(j))
      pair <- paired(reachedBy(i), reachedBy(j))
    } yield pair
    val onOneLine = for {
      step <- steps
      (a, i) <- step.reaches.zipWithIndex
      (b, j) <- step.reaches.zipWithIndex if i < j
      pair <- paired(a, b)
    } yield pair
    (acrossSteps ++ onOneLine).flatMap { case (x, y) => Seq(x -> y, y -> x) }.toSet
  }

  /** The chains whose reads weigh 2 or more and no caller outside them does too (one root a request-handling member),
    * each moved to its shared home ([[homesOf]]): a chain is charged once, however many entry points reach it.
    */
  private def rootsOf(chains: Map[String, Chain], weight: (Set[Leaf], Together) => Int): Seq[ChainRoot] = {
    val reach = chains.keys.map(k => k -> reached(chains, k)).toMap
    val ownPairs = scala.collection.mutable.Map.empty[String, Set[(Leaf, Leaf)]]
    def pairsIn(key: String): Set[(Leaf, Leaf)] = ownPairs.getOrElseUpdate(key, pairsOf(chains(key), unit => reach(unit)._2))
    val weights = scala.collection.mutable.Map.empty[String, Int]
    // the reads one run of a chain makes both of: a pair some node it reaches makes both of
    def weighed(key: String): Int = weights.getOrElseUpdate(
      key, {
        val (nodes, leaves) = reach(key)
        weight(leaves, (a, b) => nodes.exists(n => pairsIn(n)((a, b))))
      })
    val callers = chains.toSeq.flatMap { case (k, c) => c.callees.map(_ -> k) }.groupMap(_._1)(_._2)
    val tops = reach.collect {
      case (key, (nodes, _))
          if weighed(key) >= 2 &&
            !callers.getOrElse(key, Nil).exists(c => !nodes(c) && weighed(c) >= 2) &&
            key == nodes.filter(n => reach(n)._1(key)).min =>
        key
    }.toSet
    homesOf(tops, key => reach(key)._1, weighed).toSeq
      .map { key =>
        val (nodes, leaves) = reach(key)
        ChainRoot(
          key,
          weighed(key),
          leaves.toSeq.map(l => frameOf(chains, nodes, l) -> l.site).distinct.sortBy { case (f, s) => (f, s.line, s.reaches) })
      }
      // a member's request handlers are units of their own, its row the heaviest of them (no reads summed across requests)
      .groupBy(root => memberOf(root.key))
      .map { case (member, roots) => roots.maxBy(root => (root.weight, root.key)).copy(key = member) }
      .toSeq
      .sortBy(_.key)
  }

  /** Where each top root's chain is charged: ONE ROW PER CHAIN. Two or more tops of one weight reaching one callee of
    * that weight (`open`, `watch` and a reopen driver of one stream, each calling the method whose run makes both reads)
    * are one chain made below them: it is charged once, at the topmost such callee they share -- the method reading once
    * fixes every entry point -- never once per entry point (2026-12-25: a consumer's three rows of one class counted one
    * pair three times). A top adding a read of its own weighs more, is another chain, and keeps its row (holding the
    * shared pair too); a single top stays where it is. Repeated to a fixpoint: a moved row can share a callee with
    * another. A top whose shared callees are not on one line of calls (each reached by the other or reaching it) keeps
    * its row: no one callee is the chain's.
    */
  private def homesOf(tops: Set[String], nodes: String => Set[String], weighed: String => Int): Set[String] = {
    def below(a: String, b: String): Boolean = nodes(a)(b) && !nodes(b)(a)
    def home(roots: Set[String])(root: String): String = {
      val shared = nodes(root).filter(n =>
        below(root, n) && weighed(n) == weighed(root) &&
          roots.exists(other => other != root && weighed(other) == weighed(n) && nodes(other)(n)))
      val inLine = shared.filter(n => shared.forall(m => nodes(n)(m) || nodes(m)(n)))
      inLine.filterNot(n => inLine.exists(below(_, n))).minOption.getOrElse(root)
    }
    // each step moves a row strictly down its chain, so it settles within as many steps as there are nodes
    Iterator
      .iterate(tops)(roots => roots.map(home(roots)))
      .sliding(2)
      .collectFirst { case Seq(before, after) if before == after => after }
      .getOrElse(tops)
  }

  /** A leaf's frame: the method whose line it is on, else (a read through a callee with no site of its own) the node holding it. */
  private def frameOf(chains: Map[String, Chain], nodes: Set[String], leaf: Leaf): String =
    if (leaf.id.contains('@')) unitOf(leaf) else nodes.filter(chains(_).leaves(leaf)).min

  /** The unit of work a site's read belongs to: a task's body its definer's `#task`, a request handler its own (inside
    * its member), else the member holding it.
    */
  private def unitKey(member: String, site: MixedSite, tasks: Boolean): String =
    if (tasks && site.task == "body") member + TaskSuffix
    else if (site.task.startsWith(RequestPrefix)) member + RequestSuffix + site.task.stripPrefix(RequestPrefix)
    else member

  /** The source method a read is in: its id's key, before the `@line`. */
  private[quality] def unitOf(leaf: Leaf): String = leaf.id.substring(0, leaf.id.lastIndexOf('@'))
}
