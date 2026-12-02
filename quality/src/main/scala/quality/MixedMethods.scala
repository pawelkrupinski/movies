package quality

/**
 * THE SCALA `mixed` MEASURE (CLAUDE.md, "Side effects live at the leaves"; docs/design/compute-then-commit.md): a
 * production method that performs an effect AND decides -- its cyclomatic complexity (MethodMeasures) at the design
 * rules table's `mixed-cyclomatic` limit or past it -- is a `mixed` row, `mixed<TAB><path>:<Owner.method><TAB><cyclomatic>`.
 *
 * Its effects are the build's EFFECT SITES (`sbt effectSites`, project/MixedEffects.scala), read from the class files:
 * each call that performs IO -- directly, or through a production method that reaches it (a repository, a client, an
 * injected clock) -- placed on its source line, the adapters' and composition roots' left out. A method holds the
 * sites on its lines (its lambdas and nested defs are its own, as MethodMeasures folds them). A `main` is a composition
 * root, never mixed.
 *
 * THE DOUBLE CLOCK READ (CLAUDE.md, "Read once"; docs/design/compute-then-commit.md): a production method whose call chain
 * makes two or more wall-clock reads (sites whose path to IO ends in one: [[ClockReads]], an injected `Clock`'s `instant` or
 * `millis`, a `now`, `System.currentTimeMillis`) reads the time twice in one unit of work -- a `clock-reads` row,
 * `clock-reads<TAB><path>:<Owner.method><TAB><reads>`, whatever its complexity. A monotonic read (`nanoTime`, a
 * stopwatch) measures a duration and is no such read; two reads on one line count once (a line's shortest path to IO is its site).
 * The unit is the CALL CHAIN ([[clockReads]]): the reads a method makes itself and through every method it calls, a read
 * reached twice counted once, one row at the chain's root. A site records only the shortest path through its call (one
 * implementation of a virtual call, not every override), so a chain's reads can be undercounted, never over.
 */
object MixedMethods {

  /** One effect site: `path:line`, the class file method making the call, and how it reaches IO. */
  final case class Site(path: String, line: Int, method: String, reaches: String)

  /** A mixed method: its key, where it starts, its cyclomatic complexity and the first effect site it holds. */
  final case class Mixed(key: String, path: String, line: Int, cyclomatic: Int, site: Site) {
    def module: String = path.takeWhile(_ != '/')
  }

  /** The effect sites of `sbt effectSites`' output (`path<TAB>line<TAB>method<TAB>how` a line). */
  def sites(lines: Seq[String]): Seq[Site] =
    lines.filter(_.nonEmpty).map(_.split("\t", 4)).collect {
      case Array(path, line, method, reaches) if line.forall(_.isDigit) && line.nonEmpty => Site(path, line.toInt, method, reaches)
    }

  /** The `mixed-cyclomatic` limit of the design rules table's lines (`limit<TAB>mixed-cyclomatic<TAB><n><TAB>...`). */
  def threshold(designRules: Seq[String]): Int =
    designRules.map(_.split("\t")).collectFirst { case cells if cells.length >= 3 && cells(0) == "limit" && cells(1) == "mixed-cyclomatic" => cells(2).toInt }
      .getOrElse(throw new IllegalStateException("the design rules table holds no `limit mixed-cyclomatic` row"))

  /** Every method holding an effect site at or past `threshold`, by key; a site on the lines of two (a method inside
   *  another's span) is the innermost one's. */
  def of(measured: Map[String, Seq[QualityReport.Measured]], sites: Seq[Site], threshold: Int): Seq[Mixed] = {
    val called: Map[(String, Int), Set[String]] =
      sites.groupBy(s => (s.path, s.line)).map { case (k, ss) => k -> ss.map(s => calledName(s.reaches)).toSet }
    val holder: Map[Site, QualityReport.Measured] = sites.flatMap { site =>
      measured.getOrElse(site.path, Nil).filter(m => m.method.startLine <= site.line && site.line <= m.method.endLine)
        .minByOption(_.method.lines).map(site -> _)
    }.toMap
    holder.groupBy(_._2.key).toSeq.flatMap { case (key, held) =>
      val m = held.head._2
      val path = key.takeWhile(_ != ':')
      if (m.method.cyclomatic < threshold || m.method.name == "main" || thin(path, m.method, called)) None
      else Some(Mixed(key, path, m.method.startLine, m.method.cyclomatic, held.keys.minBy(_.line)))
    }.sortBy(_.key)
  }

  /** The method a site's path starts with (`a.Stamps#now -> java.time.Clock#instant` is `now`). */
  private def calledName(reaches: String): String = {
    val first = reaches.split(" -> ").head
    first.substring(first.indexOf('#') + 1).stripSuffix("()")
  }

  /** Whether a method only dispatches (ThinDispatch): each head's scrutinee is a call that performs no effect itself --
   *  its name is none of the called names of the effect sites on its lines -- or a parameter the caller decided. */
  private def thin(path: String, method: MethodMeasures.Method, called: Map[(String, Int), Set[String]]): Boolean =
    method.dispatch.exists(_.forall(h => h.call.forall(name => (h.from to h.to).forall(line => !called.getOrElse((path, line), Set.empty)(name)))))

  /** The IO calls that read the wall clock: what a unit of work reads once. */
  val ClockReads: Seq[String] = Seq("java.time.Clock#instant", "java.time.Clock#millis", "java.time.InstantSource#instant",
    "java.time.InstantSource#millis", "java.lang.System#currentTimeMillis")

  /** Whether a site's path to IO ends in a wall-clock read: a [[ClockReads]] call or a `java.time` type's `now`. */
  def readsClock(site: Site): Boolean = {
    val io = site.reaches.split(" -> ").last.stripSuffix("()")
    ClockReads.contains(io) || io.startsWith("java.time.") && io.endsWith("#now")
  }

  /** A node's own reads and its callees: the clock reads a method makes itself (a leaf per site line) or through a callee
   *  with no site of its own (a by-name body a constructor keeps: a leaf per callee and clock call), and the methods whose
   *  reads it reaches. */
  private final case class Chain(leaves: Set[String], callees: Set[String])

  /** The `owner#name` of a class file method without the lambda suffix (`run$$anonfun$1` is `run`'s own code). */
  private def lambdaless(method: String): String = {
    val at = method.indexOf("$$anonfun$")
    (if (at < 0) method else method.substring(0, at)).stripSuffix("()")
  }

  /** Every CALL CHAIN reading the wall clock more than once, by the key of its root, with how many reads (CLAUDE.md,
   *  "Read once"): a method's reads are the clock reads its own sites make (one a source line, a lambda's and a task
   *  handed to an executor included) plus those of every method its sites call, transitively (virtual dispatch as the
   *  site's shortest path resolves it, a by-name body evaluated in the chain); a read reached by two paths (a diamond) or a
   *  cycle counts once. A chain of 2 or more reads is ONE row, at its root: the topmost method with no caller whose own
   *  reads are 2 or more (a cycle's least key); a callee under it, and a caller with one read, is none. A `main` is a
   *  composition root, left out. */
  def clockReads(measured: Map[String, Seq[QualityReport.Measured]], sites: Seq[Site]): Seq[(String, Int)] = {
    val reads: Seq[(Site, String)] = sites.groupBy(s => (s.path, s.line)).values.map(_.minBy(s => (s.reaches.length, s.reaches))).toSeq.filter(readsClock).flatMap { site =>
      measured.getOrElse(site.path, Nil).filter(m => m.method.startLine <= site.line && site.line <= m.method.endLine)
        .minByOption(_.method.lines).filter(_.method.name != "main").map(m => site -> m.key)
    }
    val holders: Map[String, Set[String]] = reads.groupBy(r => lambdaless(r._1.method)).map { case (method, rs) => method -> rs.map(_._2).toSet }
    val chains: Map[String, Chain] = reads.groupBy(_._2).map { case (key, rs) =>
      val steps = rs.map { case (site, _) => site -> site.reaches.split(" -> ").map(_.stripSuffix("()")).toSeq }
      val leaves = steps.collect { case (site, Seq(_)) => s"$key@${site.line}" } ++
        steps.collect { case (_, Seq(callee, rest @ _*)) if rest.nonEmpty && !holders.contains(lambdaless(callee)) => s"$callee>${rest.last}" }
      key -> Chain(leaves.toSet, steps.collect { case (_, Seq(callee, _*)) if holders.contains(lambdaless(callee)) => holders(lambdaless(callee)) }.flatten.toSet)
    }
    /** The methods a method's chain reaches (itself included) and the clock reads on them. */
    def reached(root: String): (Set[String], Set[String]) = {
      var seen = Set(root)
      var frontier = Seq(root)
      while (frontier.nonEmpty) {
        frontier = frontier.flatMap(chains(_).callees).filterNot(seen).distinct
        seen ++= frontier
      }
      seen -> seen.flatMap(chains(_).leaves)
    }
    val reach = chains.keys.map(k => k -> reached(k)).toMap
    val callers = chains.toSeq.flatMap { case (k, c) => c.callees.map(_ -> k) }.groupMap(_._1)(_._2)
    reach.collect { case (key, (nodes, leaves)) if leaves.size >= 2 &&
      !callers.getOrElse(key, Nil).exists(c => !nodes(c) && reach(c)._2.size >= 2) &&
      key == nodes.filter(n => reach(n)._1(key)).min => key -> leaves.size
    }.toSeq.sorted
  }

  /** The double clock reads' rows: the limit (one read a method), then a row a method reading more. */
  def clockReadRows(reads: Seq[(String, Int)]): Seq[String] = "limit\tclock-reads\t1" +: reads.map { case (k, n) => s"clock-reads\t$k\t$n" }

  /** The ratchet's rows: the limit (every mixed method needs a row), then one row a mixed method. */
  def rows(mixed: Seq[Mixed]): Seq[String] = "limit\tmixed\t0" +: mixed.map(m => s"mixed\t${m.key}\t${m.cyclomatic}")

  /** The work list: by module, most complex first -- `module<TAB>rank<TAB>key<TAB>path:line<TAB>cyclomatic<TAB>effect`. */
  def ranked(mixed: Seq[Mixed]): Seq[String] =
    "module\trank\tmethod\tat\tcyclomatic\teffect" +: mixed.groupBy(_.module).toSeq.sortBy(_._1).flatMap { case (module, ms) =>
      ms.sortBy(m => (-m.cyclomatic, m.key)).zipWithIndex.map { case (m, i) =>
        s"$module\t${i + 1}\t${m.key}\t${m.path}:${m.line}\t${m.cyclomatic}\t${shortened(m.site.reaches)} (line ${m.site.line})"
      }
    }

  /** A long path to IO cut to its first two steps and its IO call. */
  def shortened(reaches: String): String = {
    val steps = reaches.split(" -> ").toSeq
    if (steps.size <= 3) reaches else (steps.take(2) :+ "..." :+ steps.last).mkString(" -> ")
  }

  /** The report's section: how many, per module. */
  def report(mixed: Seq[Mixed], threshold: Int): Seq[String] =
    Seq("", "## Mixed methods", "", s"${mixed.size} methods perform an effect and decide (cyclomatic $threshold or more):", "",
      "| module | mixed |", "|---|---|") ++
      mixed.groupBy(_.module).toSeq.sortBy(_._1).map { case (module, ms) => s"| $module | ${ms.size} |" }
}
