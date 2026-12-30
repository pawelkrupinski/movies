package ratchets.quality

import ratchets.config.{Parallel, TsvRows}

import java.nio.file.{FileSystems, Paths}

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE PER-SOURCE SCALA RULES (2026-12-24; Paweł: add Scala quality measures through ratchets): each kind reads a
  * production source's parsed tree (a comment or a string never counts; an `import` is skipped) and writes one row a
  * source holding it, `<kind><TAB><path><TAB><count>`, limit 0: a consumer's first update freezes today's rows and a
  * row only falls.
  *
  *   - catch-all: a catch, `.recover`, `.recoverWith`, `.handle`, `.handleWith` or `.catchSome` arm catching every
  *     error (`case _`, `case e`, `case _: Throwable`, `case e: Throwable`) instead of `NonFatal` or a named type
  *     ([[CatchAlls]])
  *   - impl-suffix: a class, trait, object or enum named `...Impl`
  *   - magic-duration: a numeric duration literal outside the `val` that names it ([[DurationLiterals]])
  *   - println: `println`, `print`, `printf`, `Console.print*`, `System.out` and `System.err`
  *   - await-unsafe: `Await.result`, `Await.ready`, `Unsafe.unsafe` and any `unsafeRun*`, in a source that is no adapter
  *     (the `adapter` and `repository` globs of quality/baselines/effect-rules.tsv: a synchronous adapter over an async
  *     driver is the sanctioned blocking boundary at an IO leaf; [[Adapters]])
  *   - raw-sql: the `sql` and `infix` interpolators, and `executeQuery` / `prepareStatement` called with an argument
  *   - pool-creation: `Executors.new*`, `new ThreadPoolExecutor`, `new ScheduledThreadPoolExecutor`, `new Thread`;
  *     one row a source, so a consumer exempts the sources whose shutdown path it has verified
  *   - loop-query: a call on a `...Repo`, `...Repository` or `...Dao` value inside a loop ([[LoopQueries]])
  *   - default-collaborator, default-boolean: a parameter whose default builds or names a collaborator, and a
  *     `Boolean` parameter with a default; a data default counts for neither ([[DefaultArguments]])
  *
  * A composition root that must hold an `await-unsafe` or `pool-creation` site, or a CLI that prints, is a dated row of
  * the consumer's exception table with its reason, never a code change here.
  */
object SourceRules {

  /** What a kind reads from one source's tree. */
  final private case class Rule(kind: String, find: Tree => Seq[Safety.Finding], outsideAdapters: Boolean)

  private val Rules: Seq[Rule] = Seq(
    Rule("catch-all", CatchAlls.of, outsideAdapters = false),
    Rule("impl-suffix", implSuffixes, outsideAdapters = false),
    Rule("magic-duration", DurationLiterals.of, outsideAdapters = false),
    Rule("println", printing, outsideAdapters = false),
    Rule("await-unsafe", awaitUnsafe, outsideAdapters = true),
    Rule("raw-sql", rawSql, outsideAdapters = false),
    Rule("pool-creation", poolCreation, outsideAdapters = false),
    Rule("loop-query", LoopQueries.of, outsideAdapters = false),
    Rule(DefaultArguments.Collaborator, defaults(DefaultArguments.Collaborator), outsideAdapters = false),
    Rule(DefaultArguments.Boolean, defaults(DefaultArguments.Boolean), outsideAdapters = false)
  )

  /** Every kind the rules measure. */
  val Kinds: Seq[String] = Rules.map(_.kind)

  /** The sources a kind that leaves the adapters out does not read: the effect rules' `adapter` / `repository` globs. */
  trait Adapters {
    def isAdapter(path: String): Boolean
  }

  object Adapters {

    /** No source is an adapter: every site counts. */
    val None: Adapters = _ => false

    /** The effect rules table's `adapter` and `repository` globs (the rows MixedEffects.Rules reads as adapters; read
      * here by glob alone so the quality package takes no dependency on the bytecode one). Globs covering EVERY source
      * are refused: they would silence the kinds that leave adapters out (a `**` row, a table read against the wrong tree).
      */
    def of(ruleLines: Seq[String], paths: Iterable[String]): Adapters = {
      val matchers = TsvRows.of(ruleLines).collect {
        case Seq("adapter" | "repository", glob, _*) => FileSystems.getDefault.getPathMatcher("glob:" + glob)
      }
      val adapters: Adapters = path => matchers.exists(_.matches(Paths.get(path)))
      if (paths.nonEmpty && paths.forall(adapters.isAdapter))
        throw new IllegalStateException(
          s"${EffectMeasures.RulesTable}: its adapter rows cover all ${paths.size} production sources, so no site would count")
      adapters
    }
  }

  /** Each kind's findings by source path (a source with none left out; an adapter's sources left out of the kinds that
    * skip adapters).
    */
  def of(trees: Map[String, Tree], adapters: Adapters = Adapters.None): Map[String, Map[String, Seq[Safety.Finding]]] =
    Rules.map { rule =>
      val read = if (rule.outsideAdapters) trees.filterNot((path, _) => adapters.isAdapter(path)) else trees
      rule.kind -> Parallel.map(read.toSeq)((path, tree) => path -> rule.find(tree).sortBy(_.line)).filter(_._2.nonEmpty).toMap
    }.toMap

  /** The vacuity floor's count, then each kind's limit and its sources' counts. */
  def rows(sources: Int, found: Map[String, Map[String, Seq[Safety.Finding]]]): Seq[String] =
    s"scanned\tsource-rule-sources\t$sources" +:
      SafetyRows.perKind(Kinds, found)

  /** One line an instance: why its row counts (bin/ratchet-explain). */
  def explained(found: Map[String, Map[String, Seq[Safety.Finding]]]): Seq[String] =
    SafetyRows.perKindExplained(Kinds, found)

  /** Every node of the tree's code, the imports and exports left out. */
  private[quality] def code(tree: Tree): Seq[Tree] = tree match {
    case _: Import | _: Export => Nil
    case _                     => tree +: tree.children.flatMap(code)
  }

  private[quality] def lineOf(tree: Tree): Int = tree.pos.startLine + 1

  private def finding(tree: Tree, what: String): Safety.Finding = Safety.Finding(lineOf(tree), what)

  /** The last name of a possibly qualified name (`java.util.concurrent.Executors` -> `Executors`). */
  private[quality] def lastName(term: Term): Option[String] = term match {
    case Term.Name(name)      => Some(name)
    case Term.Select(_, name) => Some(name.value)
    case _                    => None
  }

  /** A type's own name, its qualifier and type arguments dropped (`java.util.List[A]` -> `List`). */
  private[quality] def baseName(tpe: Type): String = tpe.syntax.takeWhile(_ != '[').reverse.takeWhile(_ != '.').reverse

  private def implSuffixes(tree: Tree): Seq[Safety.Finding] =
    code(tree).collect {
      case t: Defn.Class if t.name.value.endsWith("Impl")  => finding(t, s"class ${t.name.value}")
      case t: Defn.Trait if t.name.value.endsWith("Impl")  => finding(t, s"trait ${t.name.value}")
      case t: Defn.Object if t.name.value.endsWith("Impl") => finding(t, s"object ${t.name.value}")
      case t: Defn.Enum if t.name.value.endsWith("Impl")   => finding(t, s"enum ${t.name.value}")
    }

  private val Printers = Set("println", "print", "printf")

  private def printing(tree: Tree): Seq[Safety.Finding] =
    code(tree).collect {
      case apply: Term.Apply if isPrinter(apply.fun) => finding(apply, s"${apply.fun.syntax}(...)")
      case name @ Term.Name("println") if isArgument(name) => finding(name, "println passed as a function")
      case select @ Term.Select(qualifier, Term.Name(stream @ ("out" | "err"))) if lastName(qualifier).contains("System") =>
        finding(select, s"System.$stream")
    }

  private def isArgument(name: Term.Name): Boolean = name.parent match {
    case Some(_: Term.ArgClause) => true
    case _                       => false
  }

  /** `println(...)` and its kin, bare or through `Predef` / `Console`. */
  private def isPrinter(fun: Term): Boolean = fun match {
    case Term.Name(name)                       => Printers(name)
    case Term.Select(qualifier, Term.Name(name)) => Printers(name) && lastName(qualifier).exists(Set("Predef", "Console"))
    case _                                     => false
  }

  private def awaitUnsafe(tree: Tree): Seq[Safety.Finding] =
    code(tree).collect {
      case select @ Term.Select(qualifier, Term.Name(name @ ("result" | "ready"))) if lastName(qualifier).contains("Await") =>
        finding(select, s"Await.$name")
      case select @ Term.Select(qualifier, Term.Name("unsafe")) if lastName(qualifier).contains("Unsafe") =>
        finding(select, "Unsafe.unsafe")
      case name: Term.Name if name.value.startsWith("unsafeRun") && !isSelected(name) => finding(name, name.value)
      case select @ Term.Select(_, Term.Name(name)) if name.startsWith("unsafeRun")   => finding(select, name)
    }

  private def isSelected(name: Term.Name): Boolean = name.parent.exists {
    case Term.Select(_, selected) => selected eq name
    case _                        => false
  }

  private val SqlInterpolators = Set("sql", "infix")
  private val SqlCalls = Set("executeQuery", "prepareStatement")

  private def rawSql(tree: Tree): Seq[Safety.Finding] =
    code(tree).flatMap {
      case i: Term.Interpolate if SqlInterpolators(i.prefix.value) => Seq(finding(i, s"${i.prefix.value}\"...\""))
      case apply @ Term.Apply.After_4_6_0(fun, arguments) if arguments.values.nonEmpty =>
        lastName(fun).filter(SqlCalls).map(name => finding(apply, s"$name(...)"))
      case _ => Nil
    }

  private def defaults(kind: String)(tree: Tree): Seq[Safety.Finding] =
    DefaultArguments.of(tree).collect { case (`kind`, found) => found }

  private val Pools = Set("ThreadPoolExecutor", "ScheduledThreadPoolExecutor", "Thread")

  private def poolCreation(tree: Tree): Seq[Safety.Finding] =
    code(tree).collect {
      case select @ Term.Select(qualifier, Term.Name(name))
          if name.startsWith("new") && lastName(qualifier).contains("Executors") =>
        finding(select, s"Executors.$name")
      case n: Term.New if Pools(baseName(n.init.tpe)) => finding(n, s"new ${n.init.tpe.syntax}")
      case n: Term.NewAnonymous if n.templ.inits.exists(i => Pools(baseName(i.tpe))) =>
        finding(n, s"new ${n.templ.inits.map(_.tpe.syntax).mkString(" with ")} { ... }")
    }
}
