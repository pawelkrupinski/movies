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

  import MixedChains.{ChainRoot, ChainRule, Leaf, Serving, chainRoots, lambdaless, unitOf}

  /** A mixed method: its key, where it starts, the decisions it counts and the first effect site it holds; for
    * [[explained]], every site it holds, its decisions (MethodMeasures) and the dispatch heads whose branches left the
    * count.
    */
  final case class Mixed(
      key: String,
      path: String,
      line: Int,
      decisions: Int,
      site: MixedSite,
      held: Seq[MixedSite] = Nil,
      all: Seq[MethodMeasures.Decision] = Nil,
      dispatched: Seq[ThinDispatch.Head] = Nil) {
    def module: String = path.takeWhile(_ != '/')
  }

  /** The effect sites of `sbt effectSites`' output (`path<TAB>line<TAB>method<TAB>how` a line). */
  def sites(lines: Seq[String]): Seq[MixedSite] =
    TabLines.numbered(lines, limit = 11, lineColumn = 1).collect {
      case Array(path, line, method, reaches, rest @ _*) =>
        MixedSite(
          path,
          line.toInt,
          method,
          reaches,
          rest.headOption.getOrElse(""),
          rest.drop(1).headOption.contains("stamping"),
          rest.drop(2).headOption.getOrElse(""),
          rest.drop(3).headOption.getOrElse(""),
          if (rest.drop(4).headOption.contains("polymorphic")) MixedSite.Dispatch.Polymorphic else MixedSite.Dispatch.Single,
          rest.drop(5).headOption.getOrElse(""),
          MixedSite.Branch.parse(rest.drop(6).headOption.getOrElse(""))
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
    * another's span) is the innermost one's. A site whose path only runs INTO a task the call arms (`MixedSite.task`
    * `through`) is none: the task's body is the effect, charged at its lambda in the method defining it, never twice
    * (the "side effects live at the leaves" guideline). Nor is a site that only BUILDS a route
    * ([[Serving]]): the interpreter's reads run per request, not in the method building it.
    */
  def of(measured: Map[String, Seq[QualityReport.Measured]], allSites: Seq[MixedSite], threshold: Int): Seq[Mixed] = {
    val sites = allSites.filterNot(s => s.task == "through" || s.task == Serving)
    val called: Map[(String, Int), Set[String]] =
      sites.groupBy(s => (s.path, s.line)).map { case (k, ss) => k -> ss.map(s => calledName(s.reaches)).toSet }
    val holder: Map[MixedSite, QualityReport.Measured] =
      sites.flatMap(site => MixedChains.holding(measured, site).map(site -> _)).toMap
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

  /** A method's decisions the measure counts: its cyclomatic complexity (a destructuring case already left out) less its `for`s
    * sequencing an effect, its `for ... do`s over an Option, its type-test partial functions, its two-arm matches' else
    * arms and the `&&`/`||` of its Quill quotes (MixedDecisions; Paweł, 2026-12-17 and 2026-12-19).
    */
  private[quality] def counted(method: MethodMeasures.Method): Int =
    method.cyclomatic - method.decisions.count(decision =>
      Uncounted(decision.what) || MixedDecisions.isSqlPredicate(decision.what))

  /** The decisions MethodMeasures records that `mixed` does not count. */
  private val Uncounted =
    Set(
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
    val straight = method.dispatch.filter(_.straight)
    val armLines = straight.flatMap(_.arms).flatMap { case (from, to) => from to to }.toSet
    def interleaved(h: ThinDispatch.Head, earlier: Seq[ThinDispatch.Head]): Boolean = earlier.nonEmpty && {
      val after = earlier.flatMap(_.arms).map(_._2).max
      ((after + 1) to h.to).exists(line => !armLines(line) && called.contains((path, line)))
    }
    val combining = method.operators.filter(chain => effects(chain.from, chain.to).isEmpty)
    combining ++ straight.zipWithIndex.collect {
      case (h, i) if h.call.forall(name => !effects(h.from, h.to)(name)) && h.arms.forall { case (from, to) =>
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
  def readsClock(site: MixedSite): Boolean = {
    val io = site.reaches.split(" -> ").takeRight(1).mkString.stripSuffix("()")
    ClockReads.contains(io) || io.startsWith("java.time.") && io.endsWith("#now")
  }

  /** Every CALL CHAIN reading the wall clock more than once, by the key of its root, with how many reads (the "read
    * once" rule in the author's guidelines): a method's reads are the clock reads its own sites make (one a source line, a
    * lambda's and a task handed to an executor included) plus those of every method its sites call, transitively
    * (virtual dispatch as the site's shortest path resolves it, a by-name body evaluated in the chain); a read reached
    * by two paths (a diamond) or a cycle counts once. A chain of 2 or more reads is ONE row, at its root: the topmost
    * method with no caller whose own reads are 2 or more (a cycle's least key); a callee under it, and a caller with
    * one read, is none. A `main` is a composition root, left out. A clock read that is an ADAPTER's own per-operation
    * stamp (`MixedSite.stamping`: the adapter method performs other IO too -- a paced fetch, a circuit breaker, a write's
    * `touched` time) is no read of the caller's chain; a clock PORT (an adapter whose only IO is the clock) is, and the
    * adapter's own methods are measured on their own terms. A read on a line marked `// reread: <why>`
    * ([[rereadLines]]: the clock read again after a run) is a deliberate second one, left out as [[repeatReads]] leaves
    * it.
    */
  def clockReads(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      allowed: Set[(String, Int)] = Set.empty): Seq[(String, Int)] =
    clockReadChains(measured, sites, allowed).map(_.row)

  /** [[clockReads]]' chains, each with the reads it counts. */
  def clockReadChains(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      allowed: Set[(String, Int)] = Set.empty): Seq[ChainRoot] =
    chainRoots(
      measured,
      sites.filterNot(s => s.task == Serving || allowed((s.path, s.line))),
      ChainRule(
        picked = s => readsClock(s) && !s.stamping && s.task != "through",
        source = _ => "",
        perLine = s => (s.path, s.line),
        weight = (leaves, _) => leaves.size,
        byLine = false,
        tasks = true))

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
  def readsSource(site: MixedSite): Boolean = {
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
    * a paging loop); a site on a line marked `// reread: <why>` ([[rereadLines]]) is left out. Two reads repeat only when
    * ONE RUN may make both: never two arms of one `match` or an `if`'s two sides, nor the callees and lambdas reached
    * from them (MixedSite's `branches`, from each method's control-flow graph).
    */
  def repeatReads(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      allowed: Set[(String, Int)] = Set.empty): Seq[(String, Int)] =
    repeatReadChains(measured, sites, allowed).map(_.row)

  /** [[repeatReads]]' chains, each with the reads it reaches. */
  def repeatReadChains(
      measured: Map[String, Seq[QualityReport.Measured]],
      sites: Seq[MixedSite],
      allowed: Set[(String, Int)] = Set.empty): Seq[ChainRoot] =
    chainRoots(
      measured,
      unmarked(sites.filterNot(_.task == Serving), allowed),
      ChainRule(
        picked = readsSource,
        source = _.entry,
        perLine = s => (s.path, s.line, s.entry),
        weight = repeatWeight,
        byLine = true,
        tasks = false))

  /** The sites but those on a line marked `// reread: <why>`, and those only reaching such a read through the methods
    * whose marked read it is: a caller's call of the method holding the deliberate second read is that same read, not a
    * fresh one on the caller's line (lane r-rd, 2026-12-17: DepositAddressSweeper.lostTheRecord's marked read came back
    * as a repeat on the line calling it). A method also reading the entry unmarked stays one the caller reaches.
    */
  private def unmarked(sites: Seq[MixedSite], allowed: Set[(String, Int)]): Seq[MixedSite] = {
    def head(site: MixedSite): String = lambdaless(site.reaches.split(" -> ").headOption.getOrElse(site.reaches).stripSuffix("()"))
    def readOf(site: MixedSite): (String, String) = lambdaless(site.method) -> site.entry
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

  /** The reads of a chain that repeat: per source, those with another read of it that is not [[distinct]] from them and
    * that one run makes both of (`together`: never two arms of one `match`, MixedChains' steps).
    */
  private def repeatWeight(leaves: Set[Leaf], together: MixedChains.Together): Int =
    leaves
      .groupBy(_.source)
      .values
      .map(group => group.count(l => group.exists(o => o != l && together(l, o) && !(if (unitOf(l) == unitOf(o)) distinctWithinUnit(l.site, o.site) else distinctAcrossUnits(l.site, o.site)))))
      .sum

  /** Whether two reads of one entry read DIFFERENT sources: some receiver or argument is resolved at both
    * (ClassReferences.Operands: not `?`) and unequal. A local variable is told apart by its NAME, and only inside one
    * source method (this method: a lambda, an anonymous class's method and the method holding them share their names): a
    * callee takes the caller's value under another name, so across source methods an unequal local never tells the
    * reads apart. Operands the bytecode does not resolve (a call's result, a computed value, an argument list built as
    * an array) never do either; an object made in place is told by its class alone (`N:class`:
    * `AmlOperationId.Invoice(x)` and `InvoiceCreation(y)` are two reads, `Invoice(x)` twice is one): the reads count as
    * a repeat, as they did before operands were read. A local and a field never alias in this reading (`L:path` and
    * `L:this.root` differ).
    */
  def distinctWithinUnit(a: MixedSite, b: MixedSite): Boolean = distinctOperands(a, b, token => !token.contains("?"))

  /** [[distinctWithinUnit]] for two reads in different methods: a local operand is the other method's own variable, so
    * it proves nothing.
    */
  def distinctAcrossUnits(a: MixedSite, b: MixedSite): Boolean =
    distinctOperands(a, b, token => !token.contains("?") && !LocalOperand.matcher(token).matches)

  private def distinctOperands(a: MixedSite, b: MixedSite, known: String => Boolean): Boolean = {
    val (ta, tb) = (a.operands.split(",", -1).toSeq, b.operands.split(",", -1).toSeq)
    a.operands.nonEmpty && b.operands.nonEmpty && ta.size == tb.size && ta.zip(tb).exists { case (x, y) =>
      x != y && known(x) && known(y)
    }
  }

  /** An operand rooted in a local variable of its method: `L:path`, `L:this.root`. */
  private val LocalOperand = "L:[^.]+(\\..*)?".r.pattern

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
