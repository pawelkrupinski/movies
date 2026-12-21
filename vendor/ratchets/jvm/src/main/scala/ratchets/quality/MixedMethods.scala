package ratchets.quality

/** THE SCALA `mixed`, `clock-reads` AND `repeat-reads` MEASURES (ported from
  * the earlier standalone tool's MixedMethods, 2026-12-17). Their effects are the build's EFFECT SITES (`sbt
  * effectSites`, project/MixedEffects.scala), read from the class files: each call that performs IO -- directly, or
  * through a production method that reaches it (a repository, a client, the injected clock) -- placed on its source
  * line, the adapters' and composition roots' (quality/baselines/effect-rules.tsv) left out.
  *
  * MIXED: a production method holding an effect site whose COUNTED decisions -- its cyclomatic complexity
  * (MethodMeasures) less its destructuring cases, its `for`s sequencing an effect, one arm of each two-arm match
  * (MixedDecisions), a `for ... do` over a proven Option, a type-test partial function and the branches that only
  * dispatch on a pure decision's result (ThinDispatch) -- reach the effect rules table's `mixed-cyclomatic` limit:
  * `mixed<TAB><path>:<Owner.method><TAB> <decisions>`, limit 0 (every one is a row). A method holds the sites on its
  * lines (its lambdas and nested defs are its own). A `main` is a composition root, never mixed.
  *
  * CLOCK-READS (the "read once" rule): a call chain making two or more wall-clock reads (an injected
  * `java.time.Clock`'s `instant`/`millis`, `ClockService.now`, a `java.time` `now`, `System.currentTimeMillis`) -- one
  * row at the chain's root, `clock-reads<TAB><path>:<Owner.method><TAB><reads>`, limit 1. The unit is the CALL CHAIN:
  * the reads a method makes itself and through every method it calls (virtual dispatch, by-name bodies), a read reached
  * twice counted once. A monotonic `nanoTime` is no such read. A TASK handed to a scheduler or executor (a `Runnable`
  * or `Callable` lambda, a by-name body handed to a `task-armer` helper) is a unit of its own, keyed
  * `<method>#task`.
  *
  * REPEAT-READS: the same chain rule over the sites that READ a source (the entry's name is a find, get, read, load,
  * fetch, list, count ...), the source being the site's entry (the first adapter method on its path). A chain reaching
  * one entry on two source lines is a row at its root, limit 1; a loop's one line is one read, and a deliberate second
  * read -- a read-your-write check, a compare-and-set retry -- carries `// reread: <why>` on its line or the line
  * above. Two reads of one entry are a repeat unless their receivers or arguments are RESOLVED from the bytecode and
  * differ.
  *
  * A REQUEST HANDLER (a lambda handed to an endpoint interpreter's `toRoute*` or Tapir's `serverLogic*`; the site's
  * `task` is `request:<handler>`) is a unit of work of its own in both chain measures, as a Play action is one method: a controller's `routes` value builds every endpoint's handler, and two endpoints each reading a client
  * once are no repeat. Its row stays at the member, the heaviest handler's. A call that only BUILDS a route (`serving`)
  * reaches the interpreter's per-request reads, which are no read of the building member and no effect of it.
  */
object MixedMethods {

  /** One effect site: `path:line`, the class file method making the call, how it reaches IO, and its ENTRY -- the
    * source it reads or writes: the first adapter method on its path (`a.repo.OrderRepo#find`), else the last
    * production method before the IO call, else the IO call itself; empty in a file written before the entry column.
    * `stamping`: the entry is an ADAPTER's method that also performs other IO, so a clock read on its path is the
    * adapter's own per-operation stamp (a paced fetch's, a breaker's, a write's `touched` time), not the caller's unit
    * of work reading the time. `task`: `body` when the site's method is a lambda built as a `Runnable` or `Callable`
    * (what a scheduler or executor runs), `through` when its path runs into one: a task's reads are a unit of work of
    * their own, not the reads of whoever arms it. `operands`: what the call in `method` reads as receiver and
    * arguments, comma-joined (`L3,S:a.B.c,"text`, `?` unresolved; see [[distinct]]), empty when none is resolved.
    */
  final case class Site(
      path: String,
      line: Int,
      method: String,
      reaches: String,
      entry: String = "",
      stamping: Boolean = false,
      task: String = "",
      operands: String = "")

  /** A mixed method: its key, where it starts, the decisions it counts and the first effect site it holds; for
    * [[explained]], every site it holds, its decisions (MethodMeasures) and the dispatch heads whose branches left the
    * count.
    */
  final case class Mixed(
      key: String,
      path: String,
      line: Int,
      decisions: Int,
      site: Site,
      held: Seq[Site] = Nil,
      all: Seq[MethodMeasures.Decision] = Nil,
      dispatched: Seq[ThinDispatch.Head] = Nil) {
    def module: String = path.takeWhile(_ != '/')
  }

  /** The effect sites of `sbt effectSites`' output (`path<TAB>line<TAB>method<TAB>how` a line). */
  def sites(lines: Seq[String]): Seq[Site] =
    lines.filter(_.nonEmpty).map(_.split("\t", 8)).collect {
      case Array(path, line, method, reaches, rest @ _*) if line.forall(_.isDigit) && line.nonEmpty =>
        Site(
          path,
          line.toInt,
          method,
          reaches,
          rest.headOption.getOrElse(""),
          rest.drop(1).headOption.contains("stamping"),
          rest.drop(2).headOption.getOrElse(""),
          rest.drop(3).headOption.getOrElse("")
        )
    }

  /** The `mixed-cyclomatic` limit of the design rules table's lines (`limit<TAB>mixed-cyclomatic<TAB><n><TAB>...`). */
  def threshold(designRules: Seq[String]): Int =
    designRules
      .map(_.split("\t"))
      .collectFirst {
        case cells if cells.length >= 3 && cells(0) == "limit" && cells(1) == "mixed-cyclomatic" => cells(2).toInt
      }
      .getOrElse(
        throw new IllegalStateException("quality/baselines/effect-rules.tsv holds no `limit mixed-cyclomatic` row"))

  /** Every method holding an effect site at or past `threshold`, by key; a site on the lines of two (a method inside
    * another's span) is the innermost one's. A site whose path only runs INTO a task the call arms (`Site.task`
    * `through`) is none: the task's body is the effect, charged at its lambda in the method defining it, never twice
    * (the "side effects live at the leaves" guideline). Nor is a site that only BUILDS a route
    * ([[Serving]]): the interpreter's reads run per request, not in the method building it.
    */
  def of(measured: Map[String, Seq[QualityReport.Measured]], allSites: Seq[Site], threshold: Int): Seq[Mixed] = {
    val sites = allSites.filterNot(s => s.task == "through" || s.task == Serving)
    val called: Map[(String, Int), Set[String]] =
      sites.groupBy(s => (s.path, s.line)).map { case (k, ss) => k -> ss.map(s => calledName(s.reaches)).toSet }
    val holder: Map[Site, QualityReport.Measured] = sites.flatMap { site =>
      measured
        .getOrElse(site.path, Nil)
        .filter(m => m.method.startLine <= site.line && site.line <= m.method.endLine)
        .minByOption(_.method.lines)
        .map(site -> _)
    }.toMap
    holder
      .groupBy(_._2.key)
      .toSeq
      .flatMap { case (key, held) =>
        val m = held.values.minBy(_.method.startLine) // one method holds every site of the key
        val path = key.takeWhile(_ != ':')
        val dispatched = dispatching(path, m.method, called)
        val decisions = counted(m.method) - dispatched.map(_.branches).sum
        if (decisions < threshold || m.method.name == "main") None
        else
          Some(
            Mixed(
              key,
              path,
              m.method.startLine,
              decisions,
              held.keys.minBy(_.line),
              held.keys.toSeq.sortBy(s => (s.line, s.reaches)),
              m.method.decisions,
              dispatched))
      }
      .sortBy(_.key)
  }

  /** A method's decisions the measure counts: its cyclomatic complexity less its destructuring cases, its `for`s
    * sequencing an effect, its `for ... do`s over an Option, its type-test partial functions, its two-arm matches' else
    * arms and the `&&`/`||` of its Quill quotes (MixedDecisions; Paweł, 2026-12-17 and 2026-12-19).
    */
  private[quality] def counted(method: MethodMeasures.Method): Int =
    method.cyclomatic - method.decisions.count(decision =>
      Uncounted(decision.what) || MixedDecisions.isSqlPredicate(decision.what))

  /** The decisions MethodMeasures records that `mixed` does not count. */
  private val Uncounted =
    Set(
      MethodMeasures.DestructuringCase,
      MixedDecisions.SequencingFor,
      MixedDecisions.OptionalFor,
      MixedDecisions.TypeTestCase,
      MixedDecisions.TwoArmCase)

  /** The method a site's path starts with (`a.Stamps#now -> java.time.Clock#instant` is `now`). */
  private def calledName(reaches: String): String = {
    val first = reaches.split(" -> ").headOption.getOrElse(reaches)
    first.substring(first.indexOf('#') + 1).stripSuffix("()")
  }

  /** The dispatch heads whose branches leave a method's COUNTED decisions (its cyclomatic complexity less their
    * branches): the branches that only dispatch on a pure decision's result (ThinDispatch, one rule). A head is on a
    * pure decision when its scrutinee is a call that performs no effect itself -- its name is none of the called names
    * of the effect sites on its lines -- or a parameter the caller decided. A straight head's branches leave the count
    * when each arm holds one effect at most and no effect sits between an earlier straight head and its own decision
    * (IO interleaved between decisions). A chain of boolean operators that only combines values
    * (ThinDispatch.operators) with no effect site on its lines leaves too. Anything else counts: inline deciding,
    * guards, fat arms.
    */
  private def dispatching(
      path: String,
      method: MethodMeasures.Method,
      called: Map[(String, Int), Set[String]]): Seq[ThinDispatch.Head] = {
    def effects(from: Int, to: Int): Set[String] =
      (from to to).flatMap(line => called.getOrElse((path, line), Set.empty)).toSet
    def pure(h: ThinDispatch.Head): Boolean = h.call.forall(name => !effects(h.from, h.to)(name))
    val straight = method.dispatch.filter(_.straight)
    val armLines = straight.flatMap(_.arms).flatMap { case (from, to) => from to to }.toSet
    def interleaved(h: ThinDispatch.Head, earlier: Seq[ThinDispatch.Head]): Boolean = earlier.nonEmpty && {
      val after = earlier.flatMap(_.arms).map(_._2).max
      ((after + 1) to h.to).exists(line => !armLines(line) && called.contains((path, line)))
    }
    val combining = method.operators.filter(chain => effects(chain.from, chain.to).isEmpty)
    combining ++ straight.zipWithIndex.collect {
      case (h, i) if pure(h) && h.arms.forall { case (from, to) =>
            effects(from, to).size <= 1
          } && !interleaved(h, straight.take(i)) =>
        h
    }
  }

  /** The IO calls that read the wall clock: what a unit of work reads once. */
  val ClockReads: Seq[String] = Seq(
    "java.time.Clock#instant",
    "java.time.Clock#millis",
    "java.time.InstantSource#instant",
    "java.time.InstantSource#millis",
    "java.lang.System#currentTimeMillis"
  )

  /** Whether a site's path to IO ends in a wall-clock read: a [[ClockReads]] call or a `java.time` type's `now`. */
  def readsClock(site: Site): Boolean = {
    val io = site.reaches.split(" -> ").takeRight(1).mkString.stripSuffix("()")
    ClockReads.contains(io) || io.startsWith("java.time.") && io.endsWith("#now")
  }

  /** One read of a chain: where (`id`, a source line or a callee's IO call) and of what (`source`: the clock, or a
    * read's entry). The site it was read at rides in a second parameter list: which operands it read tells two reads of
    * one entry apart ([[repeatWeight]]), and is no part of a read's identity.
    */
  final private case class Leaf(id: String, source: String)(val site: Site)

  /** A node's own reads and its callees: the reads a method makes itself (a leaf per site line) or through a callee
    * with no site of its own (a by-name body a constructor keeps: a leaf per callee and IO call), and the methods whose
    * reads it reaches.
    */
  final private case class Chain(leaves: Set[Leaf], callees: Set[String])

  /** The `owner#name` of a class file method without the lambda suffix (`run$$anonfun$1` is `run`'s own code). */
  private def lambdaless(method: String): String = {
    val at = method.indexOf("$$anonfun$")
    (if (at < 0) method else method.substring(0, at)).stripSuffix("()")
  }

  /** Every CALL CHAIN reading the wall clock more than once, by the key of its root, with how many reads (the "read
    * once" rule in the author's guidelines): a method's reads are the clock reads its own sites make (one a source line, a
    * lambda's and a task handed to an executor included) plus those of every method its sites call, transitively
    * (virtual dispatch as the site's shortest path resolves it, a by-name body evaluated in the chain); a read reached
    * by two paths (a diamond) or a cycle counts once. A chain of 2 or more reads is ONE row, at its root: the topmost
    * method with no caller whose own reads are 2 or more (a cycle's least key); a callee under it, and a caller with
    * one read, is none. A `main` is a composition root, left out. A clock read that is an ADAPTER's own per-operation
    * stamp (`Site.stamping`: the adapter method performs other IO too -- a paced fetch, a circuit breaker, a write's
    * `touched` time) is no read of the caller's chain; a clock PORT (an adapter whose only IO is the clock) is, and the
    * adapter's own methods are measured on their own terms. A read on a line marked `// reread: <why>`
    * ([[rereadLines]]: the clock read again after a run) is a deliberate second one, left out as [[repeatReads]] leaves
    * it.
    */
  def clockReads(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[Site],
      allowed: Set[(String, Int)] = Set.empty): Seq[(String, Int)] =
    clockReadChains(measured, sites, allowed).map(_.row)

  /** [[clockReads]]' chains, each with the reads it counts. */
  def clockReadChains(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[Site],
      allowed: Set[(String, Int)] = Set.empty): Seq[ChainRoot] =
    chainRoots(
      measured,
      sites.filterNot(s => s.task == Serving || allowed((s.path, s.line))),
      s => readsClock(s) && !s.stamping && s.task != "through",
      _ => "",
      s => (s.path, s.line),
      _.size,
      byLine = false,
      tasks = true)

  /** A task's own unit of work: its key is the defining method's and this. */
  private val TaskSuffix = "#task"

  /** A site's `task` naming the request handler it runs in (project/MixedEffects.scala, `requestOf`):
    * `request:<owner#lambda>`.
    */
  private val RequestPrefix = "request:"

  /** A site's `task` when its call only builds a route: the interpreter's per-request reads are none of its chain. */
  val Serving = "serving"

  /** A request handler's own unit of work, inside the member defining it: the member's key, this, the handler. */
  private val RequestSuffix = "#request:"

  /** The member key a chain node's row is written under: a request handler's unit is its defining member's. */
  private def memberOf(key: String): String = key.indexOf(RequestSuffix) match {
    case -1 => key
    case at => key.substring(0, at)
  }

  /** The method-name prefixes of a READ entry point (a find, a load, a count ...): a call that returns the source's
    * state.
    */
  private val ReadNames =
    Seq("find", "get", "read", "load", "fetch", "list", "count", "exists", "lookup", "lines", "is", "has")

  /** What a wrapper's path ends in when it names no source: `blocking` (its body may block) and `Await.result` (a
    * future is waited for; the read is the site inside the future). A site reaching IO only through them has the
    * WRAPPER as its entry (`reading$1`, `read$2`, whose names merely start like a read's).
    */
  private val WaitMarkers = Set("scala.concurrent.package$#blocking", "scala.concurrent.Await$#result")

  /** Whether a site reads a source that can change meanwhile: its entry's name is a read's, and it is no clock read and
    * no mere `blocking` / `Await.result` marker (the read inside the wrapper is a site of its own, keyed by its own
    * entry and operands).
    */
  def readsSource(site: Site): Boolean = {
    val name = site.entry.substring(site.entry.indexOf('#') + 1).stripSuffix("()")
    site.entry.nonEmpty && !readsClock(site) && !WaitMarkers(
      site.reaches.split(" -> ").takeRight(1).mkString.stripSuffix("()")) && ReadNames.exists(name.startsWith)
  }

  /** The lines carrying a `// reread: <why>` marker (or just under one): a deliberate second read -- a read-your-write
    * check after our own write, a compare-and-set retry's refetch, the clock read again after a run -- whose sites are no
    * repeat ([[repeatReads]]) and no second clock read ([[clockReads]]).
    */
  def rereadLines(path: String, text: String): Set[(String, Int)] =
    text.linesIterator.zipWithIndex
      .collect { case (l, i) if "//\\s*reread:\\s*\\S".r.findFirstIn(l).isDefined => Seq(i + 1, i + 2) }
      .flatten
      .map(path -> _)
      .toSet

  /** Every CALL CHAIN fetching one source twice, by the key of its root, with how many of its reads repeat (the "read
    * once" rule in the author's guidelines): the chain rule of [[clockReads]] over the sites that read ([[readsSource]]), a
    * source being a site's entry -- the same adapter method reached on two source lines (a loop's one line is one read:
    * a paging loop); a site on a line marked `// reread: <why>` ([[rereadLines]]) is left out.
    */
  def repeatReads(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[Site],
      allowed: Set[(String, Int)] = Set.empty): Seq[(String, Int)] =
    repeatReadChains(measured, sites, allowed).map(_.row)

  /** [[repeatReads]]' chains, each with the reads it reaches. */
  def repeatReadChains(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[Site],
      allowed: Set[(String, Int)] = Set.empty): Seq[ChainRoot] =
    chainRoots(
      measured,
      unmarked(sites.filterNot(_.task == Serving), allowed),
      readsSource,
      _.entry,
      s => (s.path, s.line, s.entry),
      repeatWeight,
      byLine = true,
      tasks = false
    )

  /** The sites but those on a line marked `// reread: <why>`, and those only reaching such a read through the methods
    * whose marked read it is: a caller's call of the method holding the deliberate second read is that same read, not a
    * fresh one on the caller's line (lane r-rd, 2026-12-17: DepositAddressSweeper.lostTheRecord's marked read came back
    * as a repeat on the line calling it). A method also reading the entry unmarked stays one the caller reaches.
    */
  private def unmarked(sites: Seq[Site], allowed: Set[(String, Int)]): Seq[Site] = {
    def head(site: Site): String = lambdaless(site.reaches.split(" -> ").headOption.getOrElse(site.reaches).stripSuffix("()"))
    def readOf(site: Site): (String, String) = lambdaless(site.method) -> site.entry
    var kept = sites.filterNot(s => allowed((s.path, s.line)))
    var marked = sites.filter(s => allowed((s.path, s.line))).map(readOf).toSet -- kept.map(readOf)
    var changed = marked.nonEmpty
    while (changed) {
      val through = kept.filter(s => s.entry.nonEmpty && marked((head(s), s.entry)))
      kept = kept.filterNot(through.contains)
      marked ++= through.map(readOf).toSet -- kept.map(readOf)
      changed = through.nonEmpty
    }
    kept
  }

  /** The source method a read is in: its id's key, before the `@line`. */
  private def unitOf(leaf: Leaf): String = leaf.id.substring(0, leaf.id.lastIndexOf('@'))

  /** The reads of a chain that repeat: per source, those with another read of it that is not [[distinct]] from them. */
  private def repeatWeight(leaves: Set[Leaf]): Int =
    leaves
      .groupBy(_.source)
      .values
      .map(group => group.count(l => group.exists(o => o != l && !distinct(l.site, o.site, unitOf(l) == unitOf(o)))))
      .sum

  /** Whether two reads of one entry read DIFFERENT sources: some receiver or argument is resolved at both
    * (ClassReferences.Operands: not `?`) and unequal. A local variable is told apart by its NAME, and only inside one
    * source method (`sameUnit`: a lambda, an anonymous class's method and the method holding them share their names): a
    * callee takes the caller's value under another name, so across source methods an unequal local never tells the
    * reads apart. Operands the bytecode does not resolve (a call's result, a computed value, an argument list built as
    * an array) never do either; an object made in place is told by its class alone (`N:class`:
    * `AmlOperationId.Invoice(x)` and `InvoiceCreation(y)` are two reads, `Invoice(x)` twice is one): the reads count as
    * a repeat, as they did before operands were read. A local and a field never alias in this reading (`L:path` and
    * `L:this.root` differ).
    */
  def distinct(a: Site, b: Site, sameUnit: Boolean): Boolean = {
    def known(token: String): Boolean = !token.contains("?") && (sameUnit || !LocalOperand.matcher(token).matches)
    val (ta, tb) = (a.operands.split(",", -1).toSeq, b.operands.split(",", -1).toSeq)
    a.operands.nonEmpty && b.operands.nonEmpty && ta.size == tb.size && ta.zip(tb).exists { case (x, y) =>
      x != y && known(x) && known(y)
    }
  }

  /** An operand rooted in a local variable of its method: `L:path`, `L:this.root`. */
  private val LocalOperand = "L:[^.]+(\\..*)?".r.pattern

  /** A call chain's root past its limit: its key, its weight (the row's value) and the reads it reaches, each with the
    * frame (a method's key) making it -- what bin/ratchet-explain lists.
    */
  final case class ChainRoot(key: String, weight: Int, reads: Seq[(String, Site)]) {
    def row: (String, Int) = key -> weight
  }

  /** The chain rule: the roots of the call chains whose reads weigh 2 or more, with the weight. A read through a callee
    * with no site of its own is one per source line when `byLine` (two calls of one port are two fetches), else one per
    * callee.
    */
  private def chainRoots(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[Site],
      picked: Site => Boolean,
      source: Site => String,
      perLine: Site => Any,
      weight: Set[Leaf] => Int,
      byLine: Boolean,
      tasks: Boolean): Seq[ChainRoot] = {
    val reads: Seq[(Site, String)] = sites
      .groupBy(perLine)
      .values
      .map(_.minBy(s => (s.reaches.length, s.reaches)))
      .toSeq
      .filter(picked)
      .flatMap { site =>
        measured
          .getOrElse(site.path, Nil)
          .filter(m => m.method.startLine <= site.line && site.line <= m.method.endLine)
          .minByOption(_.method.lines)
          .filter(_.method.name != "main")
          .map(m => site -> unitKey(m.key, site, tasks))
      }
    // a task's body is no callee of its definer: it runs later, as a unit of its own; nor is a request handler's
    val holders: Map[String, Set[String]] =
      reads
        .filterNot(r => r._2.endsWith(TaskSuffix) || r._2.contains(RequestSuffix))
        .groupBy(r => lambdaless(r._1.method))
        .map { case (method, rs) =>
          method -> rs.map(_._2).toSet
        }
    val steps: Map[String, Seq[(Site, Seq[String])]] =
      reads.groupBy(_._2).map { case (key, rs) =>
        key -> rs.map { case (site, _) => site -> site.reaches.split(" -> ").map(_.stripSuffix("()")).toSeq }
      }
    // a read made on a source line of its own method: one leaf, whoever reaches it
    val direct: Map[String, Set[Leaf]] =
      steps.map { case (key, ss) =>
        key -> ss.collect { case (site, Seq(_)) => Leaf(s"$key@${site.line}", source(site))(site) }.toSet
      }
    val chains: Map[String, Chain] = steps.map { case (key, ss) =>
      // a clock read's path through a method holding reads of its own ends in one of them: that read is the leaf, never a second one named by the call
      // (a source fetched on two call lines is two fetches, so byLine keeps a leaf a call line)
      def readThrough(path: Seq[String]): Option[Set[Leaf]] =
        if (byLine) None
        else path.init.reverseIterator.map(lambdaless).find(holders.contains).map(holders(_).flatMap(direct))
      val leaves = direct(key) ++ ss.collect {
        case (site, path @ Seq(callee, rest @ _*)) if rest.nonEmpty && !holders.contains(lambdaless(callee)) =>
          readThrough(path).getOrElse(
            Set(Leaf(if (byLine) s"$key@${site.line}" else s"$callee>${rest.lastOption.getOrElse("")}", source(site))(site)))
      }.flatten
      key -> Chain(
        leaves,
        ss.collect { case (_, Seq(callee, _*)) if holders.contains(lambdaless(callee)) => holders(lambdaless(callee)) }
          .flatten
          .toSet)
    }

    /** The methods a method's chain reaches (itself included) and the reads on them. */
    def reached(root: String): (Set[String], Set[Leaf]) = {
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
    reach
      .collect {
        case (key, (nodes, leaves))
            if weight(leaves) >= 2 &&
              !callers.getOrElse(key, Nil).exists(c => !nodes(c) && weight(reach(c)._2) >= 2) &&
              key == nodes.filter(n => reach(n)._1(key)).min =>
          // a leaf's frame: the method whose line it is on, else (a read through a callee with no site of its own) the node holding it
          def frame(leaf: Leaf): String =
            if (leaf.id.contains('@')) unitOf(leaf) else nodes.filter(chains(_).leaves(leaf)).min
          ChainRoot(
            key,
            weight(leaves),
            leaves.toSeq.map(l => frame(l) -> l.site).distinct.sortBy { case (f, s) => (f, s.line, s.reaches) })
      }
      .toSeq
      // a member's request handlers are units of their own, its row the heaviest of them (no reads summed across requests)
      .groupBy(root => memberOf(root.key))
      .map { case (member, roots) => roots.maxBy(root => (root.weight, root.key)).copy(key = member) }
      .toSeq
      .sortBy(_.key)
  }

  /** The unit of work a site's read belongs to: a task's body its definer's `#task`, a request handler its own (inside
    * its member), else the member holding it.
    */
  private def unitKey(member: String, site: Site, tasks: Boolean): String =
    if (tasks && site.task == "body") member + TaskSuffix
    else if (site.task.startsWith(RequestPrefix)) member + RequestSuffix + site.task.stripPrefix(RequestPrefix)
    else member

  /** The double clock reads' rows: the limit (one read a method), then a row a method reading more. */
  def clockReadRows(reads: Seq[(String, Int)]): Seq[String] = "limit\tclock-reads\t1" +: reads.map { case (k, n) =>
    s"clock-reads\t$k\t$n"
  }

  /** The repeated reads' rows: the limit (a source read once a chain), then a row a chain reading one twice. */
  def repeatReadRows(reads: Seq[(String, Int)]): Seq[String] = "limit\trepeat-reads\t1" +: reads.map { case (k, n) =>
    s"repeat-reads\t$k\t$n"
  }

  /** The ratchet's rows: the limit (every mixed method needs a row), then one row a mixed method. */
  def rows(mixed: Seq[Mixed]): Seq[String] = "limit\tmixed\t0" +: mixed.map(m => s"mixed\t${m.key}\t${m.decisions}")

  /** WHY each row counts (bin/ratchet-explain; QualityReport `--explain`), `kind<TAB>key<TAB>what<TAB>where<TAB>detail`
    * a line: a `mixed` method's effect sites (`site`, `path:line`, its path to IO and its task column), its decisions
    * (`decision`, `path:line`, what) and the dispatch heads whose branches left the count (`dispatch`, `path:from-to`,
    * `-<branches> <call>`); a `clock-reads` or `repeat-reads` chain's reads (`read`, `path:line`,
    * `<frame>  <entry>  <path to IO>`).
    */
  def explained(mixed: Seq[Mixed], clock: Seq[ChainRoot], repeats: Seq[ChainRoot]): Seq[String] = {
    def chain(kind: String, roots: Seq[ChainRoot]): Seq[String] = roots.flatMap { r =>
      r.reads.map { case (frame, s) =>
        s"$kind\t${r.key}\tread\t${s.path}:${s.line}\t$frame\t${s.entry}\t${s.reaches}\t${s.task}"
      }
    }
    mixed.flatMap { m =>
      m.held.map(s => s"mixed\t${m.key}\tsite\t${s.path}:${s.line}\t${s.reaches}\t${s.task}") ++
        m.all.map(d => s"mixed\t${m.key}\tdecision\t${m.path}:${d.line}\t${d.what}") ++
        m.dispatched.map(h =>
          s"mixed\t${m.key}\tdispatch\t${m.path}:${h.from}-${h.to}\t-${h.branches}\t${h.call.getOrElse("(a parameter)")}")
    } ++ chain("clock-reads", clock) ++ chain("repeat-reads", repeats)
  }

  /** A long path to IO cut to its first two steps and its IO call. */
  def shortened(reaches: String): String = {
    val steps = reaches.split(" -> ").toSeq
    if (steps.size <= 3) reaches else (steps.take(2) :+ "..." :+ steps.lastOption.getOrElse(reaches)).mkString(" -> ")
  }

  /** The report's section: how many, per module. */
  def report(mixed: Seq[Mixed], threshold: Int): Seq[String] =
    Seq(
      "",
      "## Mixed methods",
      "",
      s"${mixed.size} methods perform an effect and decide ($threshold counted decisions or more):",
      "",
      "| module | mixed |",
      "|---|---|"
    ) ++
      mixed.groupBy(_.module).toSeq.sortBy(_._1).map { case (module, ms) => s"| $module | ${ms.size} |" }
}
