package ratchets.quality

/** THE CALL-CHAIN RULE the `clock-reads` and `repeat-reads` measures share (MixedMethods): the reads a method makes
  * itself and through every method it calls, one row at the chain's root when they weigh 2 or more. A task handed to
  * a scheduler and a request handler are units of work of their own.
  */
object MixedChains {

  /** One read of a chain: where (`id`, a source line or a callee's IO call) and of what (`source`: the clock, or a
    * read's entry). The site it was read at rides in a second parameter list: which operands it read tells two reads of
    * one entry apart ([[repeatWeight]]), and is no part of a read's identity.
    */
  final private[quality] case class Leaf(id: String, source: String)(val site: MixedSite)

  /** A node's own reads and its callees: the reads a method makes itself (a leaf per site line) or through a callee
    * with no site of its own (a by-name body a constructor keeps: a leaf per callee and IO call), and the methods whose
    * reads it reaches.
    */
  final private case class Chain(leaves: Set[Leaf], callees: Set[String])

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
    */
  def chainRoots(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      rule: ChainRule): Seq[ChainRoot] =
    rootsOf(chainsOf(readsOf(measured, sites, rule), rule), rule.weight)

  /** How a chain rule picks and weighs reads: `picked` the sites that count, `source` the source a read is of,
    * `perLine` what makes two sites one read, `weight` a chain's reads' weight, `byLine` whether a read through a
    * callee with no site of its own is one per source line (else per callee), `tasks` whether a task's body is a unit
    * of its own.
    */
  final case class ChainRule(
      picked: MixedSite => Boolean,
      source: MixedSite => String,
      perLine: MixedSite => Any,
      weight: Set[Leaf] => Int,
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
      .flatMap { site =>
        holding(measured, site).filter(_.method.name != "main").map(m => site -> unitKey(m.key, site, rule.tasks))
      }

  /** The innermost measured method whose lines hold `site`. */
  def holding(measured: Map[String, Seq[QualityReport.Measured]], site: MixedSite): Option[QualityReport.Measured] =
    measured
      .getOrElse(site.path, Nil)
      .filter(m => m.method.startLine <= site.line && site.line <= m.method.endLine)
      .minByOption(_.method.lines)

  /** Each unit's own reads and callees. */
  private def chainsOf(reads: Seq[(MixedSite, String)], rule: ChainRule): Map[String, Chain] = {
    val holders = holdersOf(reads)
    val steps: Map[String, Seq[(MixedSite, Seq[String])]] =
      reads.groupBy(_._2).map { case (key, rs) =>
        key -> rs.map { case (site, _) => site -> site.reaches.split(" -> ").map(_.stripSuffix("()")).toSeq }
      }
    // a read made on a source line of its own method: one leaf, whoever reaches it
    val direct: Map[String, Set[Leaf]] =
      steps.map { case (key, ss) =>
        key -> ss.collect { case (site, Seq(_)) => Leaf(s"$key@${site.line}", rule.source(site))(site) }.toSet
      }
    steps.map { case (key, ss) =>
      key -> Chain(direct(key) ++ leavesThroughCallees(key, ss, holders, direct, rule), calleesOf(ss, holders))
    }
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

  /** The leaves a unit reads through a callee holding no reads of its own. A clock read's path through a method
    * holding reads of its own ends in one of them: that read is the leaf, never a second one named by the call (a
    * source fetched on two call lines is two fetches, so byLine keeps a leaf a call line).
    */
  private def leavesThroughCallees(
      key: String,
      steps: Seq[(MixedSite, Seq[String])],
      holders: Map[String, Set[String]],
      direct: Map[String, Set[Leaf]],
      rule: ChainRule): Set[Leaf] =
    steps.collect {
      case (site, path @ Seq(callee, rest @ _*)) if rest.nonEmpty && !holders.contains(lambdaless(callee)) =>
        readThrough(path, holders, direct, rule.byLine).getOrElse(
          Set(
            Leaf(
              if (rule.byLine) s"$key@${site.line}" else s"$callee>${rest.lastOption.getOrElse("")}",
              rule.source(site))(site)))
    }.flatten.toSet

  /** The units a unit's reads reach through callees that hold reads of their own. */
  private def calleesOf(steps: Seq[(MixedSite, Seq[String])], holders: Map[String, Set[String]]): Set[String] =
    steps.collect { case (_, Seq(callee, _*)) if holders.contains(lambdaless(callee)) => holders(lambdaless(callee)) }
      .flatten
      .toSet

  private def readThrough(
      path: Seq[String],
      holders: Map[String, Set[String]],
      direct: Map[String, Set[Leaf]],
      byLine: Boolean): Option[Set[Leaf]] =
    if (byLine) None
    else path.init.reverseIterator.map(lambdaless).find(holders.contains).map(holders(_).flatMap(direct))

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

  /** The chains whose reads weigh 2 or more and no caller outside them does too: one root a request-handling member. */
  private def rootsOf(chains: Map[String, Chain], weight: Set[Leaf] => Int): Seq[ChainRoot] = {
    val reach = chains.keys.map(k => k -> reached(chains, k)).toMap
    val callers = chains.toSeq.flatMap { case (k, c) => c.callees.map(_ -> k) }.groupMap(_._1)(_._2)
    reach
      .collect {
        case (key, (nodes, leaves))
            if weight(leaves) >= 2 &&
              !callers.getOrElse(key, Nil).exists(c => !nodes(c) && weight(reach(c)._2) >= 2) &&
              key == nodes.filter(n => reach(n)._1(key)).min =>
          ChainRoot(
            key,
            weight(leaves),
            leaves.toSeq.map(l => frameOf(chains, nodes, l) -> l.site).distinct.sortBy { case (f, s) =>
              (f, s.line, s.reaches)
            })
      }
      .toSeq
      // a member's request handlers are units of their own, its row the heaviest of them (no reads summed across requests)
      .groupBy(root => memberOf(root.key))
      .map { case (member, roots) => roots.maxBy(root => (root.weight, root.key)).copy(key = member) }
      .toSeq
      .sortBy(_.key)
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
