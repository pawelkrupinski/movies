package ratchets.quality

import ratchets.config.{Knowledge, MeasureRules}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.Executors

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.tokens.Token
import scala.meta.transversers.XtensionCollectionLikeUI

/** A FAMILY OF IMPLEMENTATIONS, REVIEWED AS ONE (2026-12-15, ported from the earlier tool's
  * `quality.Families` at 87cb8ab1836; Paweł's "Implementation families rule — for acme"). In the first codebase measured the HttpFetch
  * family had ~70 implementations holding 5 failure classifiers, ~6 request journals, 4 gap leaves and 4 outcome
  * memories, and every file passed every per-file measure: the smell lives in the FAMILY, so it is measured there.
  *
  * A FAMILY is an open abstraction -- a trait or abstract class, not sealed, declaring at least one abstract member --
  * and every type reaching it through `extends` / `with`, read from every production source
  * ([[QualityReport.productionSources]]) and every test source ([[TestClones.testSources]]: each module's
  * `src/test/scala`, the `*_it`, `*_e2e`, smoke and postdeploy modules included, and the `test-kit-module` rows' main code). Its MEMBERS are
  * the concrete ones: classes, objects, givens and anonymous instances (`new T { ... }`), spec-local stubs included;
  * its BASES the abstract ones in between (a forwarding class, a narrowed trait). A sub-abstraction is folded into the
  * family of the topmost abstraction it reaches, so one family is one row. A parent's name is resolved as the compiler
  * would see it from the source (its package, its imports, a unique simple name); a name that stays ambiguous is no
  * edge. Read from the sources rather than the class files because every measure below reads the members' bodies.
  *
  * A family is measured when it has [[Limits.minimum]] members, or [[Limits.minimumCloned]] when two of them share a
  * clone. Its components:
  *
  *   - members: its concrete implementations, production and test; JUDGED, all but the scenario-data stubs (below)
  *   - clones: CPD over the family's members only, at [[CloneTokens]] tokens (lower than the global 50): every group
  *     spanning two members or more whose copied TOKENS hold logic ([[logicPlaces]]: a shared constructor header, or a
  *     method's signature with the closing token of the method before it, is the family's shape, no clone), the groups
  *     spanning the same members one clone (CPD cuts an edited copy into several)
  *   - concepts: a helper (a def that overrides nothing the family declares, of [[HelperTokens]] tokens or more,
  *     holding logic) whose normalised name ([[normalised]]) is in two members or more with similar bodies
  *     (token-bigram Jaccard at least [[Similar]]), each name once
  *   - bypass: members wrapping another member (a constructor parameter, or an abstract member, of the family's type)
  *     that extend the bare abstraction while the family has a FORWARDING BASE (an abstract base that wraps one)
  *   - over-limit: the members' methods past the method limits (cognitive, cyclomatic, method-lines:
  *     [[QualityReport.MethodLimits]])
  *   - drift: the clone groups and concepts a test member (a spec's stub, a test kit's fake) shares with a production
  *     member: a fake re-implementing the real logic, each shape once
  *
  * Clones and concepts count DISTINCT shapes, and a test member holding no logic -- SCENARIO DATA, a stub of canned
  * answers, data literals or `???` ([[logicPlaces]]) -- is read for none of them: a big family repeating one harmless
  * shape is no worse than a small one. The score is the smell's DENSITY:
  *
  * {{{
  *   SMELL = 3 x drift + 2 x (clones + concepts) + over-limit
  *   SCORE = round(100 x SMELL / max(judged members, 10) + 20 x bypassing / wrapping)
  * }}}
  *
  * judged = production members + test members holding logic; wrapping = the members wrapping the family's type. A
  * family doubled with the same mix of members keeps its score, and one under 10 members is read as 10. Bypass is
  * scored as a SHARE of the wrappers, at most 20, so a family migrating onto a forwarding base it just gained does not
  * spike past the limit.
  */
object Families {

  /** The shortest token run counted as a clone between two members of one family: lower than the global 50, a family's
    * members being small and alike by design.
    */
  val CloneTokens = 30

  /** A helper shorter than this (in tokens) is an accessor or a constant, no concept. */
  val HelperTokens = 15

  /** Two helper bodies are one concept when their token-bigram sets overlap this much (Jaccard). */
  val Similar = 0.5

  /** The limits: a family is measured from `minimum` members (`minimumCloned` when two share a clone), and is a row
    * past `score`.
    */
  final case class Limits(minimum: Int, minimumCloned: Int, score: Int)

  object Limits {
    val Default: Limits = Limits(minimum = 5, minimumCloned = 3, score = 20)
  }

  /** A place in a source: its line and column, both 1-based as CPD reports them. */
  final case class Place(line: Int, column: Int) {
    def isBefore(other: Place): Boolean = line < other.line || (line == other.line && column < other.column)
  }

  /** A source to read: its repository path, text and whether it ships. */
  final case class Source(path: String, text: String, production: Boolean)

  /** What a type definition is. */
  enum Shape {
    case Trait, AbstractClass, ConcreteClass, ObjectDef, Anonymous

    def isAbstract: Boolean = this == Trait || this == AbstractClass
  }

  /** A helper def of a type: its name, first and last line and body tokens. */
  final case class Helper(name: String, line: Int, endLine: Int, tokens: Seq[String])

  /** One method of a type past a method limit: its name, line and what it passes. */
  final case class OverLimit(name: String, line: Int, what: String)

  /** Whether a type is open to implementations: a sealed hierarchy or a case class is a closed data shape. */
  enum Openness {
    case Open, Closed
  }

  /** A type definition read from a source: a named class, trait, object or given, or an anonymous instance. `id` is its
    * fully qualified name (`<path>:<line>` for an anonymous instance); `parents` and `wrapped` the type names it
    * extends and wraps (constructor parameters and abstract members), as written; `scope` its package and enclosing
    * types, `imports` what the source imports (`a.b.C`, `a.b.*`).
    */
  final case class TypeDef(
      id: String,
      name: String,
      scope: Seq[String],
      path: String,
      startLine: Int,
      endLine: Int,
      shape: Shape,
      openness: Openness,
      production: Boolean,
      parents: Seq[String],
      wrapped: Seq[String],
      abstractMembers: Int,
      declared: Set[String],
      helpers: Seq[Helper],
      overLimit: Seq[OverLimit],
      imports: Seq[String],
      defs: Int,
      logic: Seq[Place],
      pointBlocks: Seq[Seq[Int]]
  ) {
    def where: String = s"$path:$startLine"

    /** The lines of its test points' assertions ([[pointBlocks]]). */
    def pointLines: Set[Int] = pointBlocks.flatten.toSet

    /** The lines holding logic ([[logicPlaces]]). */
    def logicLines: Seq[Int] = logic.map(_.line).distinct

    /** A test member holding no logic is SCENARIO DATA: canned answers, never a smell ([[logicPlaces]]). */
    def scenario: Boolean = !production && logic.isEmpty
  }

  // ── reading a source ──

  /** The type definitions of a source, or why it could not be parsed. */
  def read(source: Source, sql: Knowledge.SqlNames): Either[String, Seq[TypeDef]] =
    MethodMeasures.parse(source.path, source.text).map(tree => typesOf(source, tree, sql))

  /** Where a definition sits: its package, enclosing types and the imports seen before it. */
  final private case class Context(pkg: Vector[String], owners: Vector[String], imports: Vector[String]) {
    def inside(owner: String): Context = copy(owners = owners :+ owner)
  }

  /** The type definitions of a parsed source. */
  def typesOf(source: Source, tree: Tree, sql: Knowledge.SqlNames): Seq[TypeDef] = {
    val methods = MethodMeasures.methods(tree, sql)
    val found = Vector.newBuilder[TypeDef]
    def add(name: String, at: Tree, shape: Shape, closed: Boolean, templ: Template, constructed: Seq[String])(
        context: Context): Unit =
      found += typeDef(source, name, context, at, shape, closed, templ, constructed, methods)
    def visitStats(stats: Seq[Stat], context: Context): Unit =
      stats.foldLeft(context.imports) { (seen, stat) =>
        val now = seen ++ importsOf(stat)
        visit(stat, context.copy(imports = now))
        now
      }
    def visit(t: Tree, context: Context): Unit = t match {
      case p: Pkg =>
        visitStats(p.body.stats, context.copy(pkg = context.pkg ++ p.ref.syntax.split('.')))
      case c: Defn.Class =>
        val shape = if (c.mods.exists(_.is[Mod.Abstract])) Shape.AbstractClass else Shape.ConcreteClass
        val closed = c.mods.exists(m => m.is[Mod.Case] || m.is[Mod.Sealed])
        add(c.name.value, c, shape, closed, c.templ, constructorTypes(c.ctor.paramClauses))(context)
        visitStats(c.templ.body.stats, context.inside(c.name.value))
      case declared: Defn.Trait =>
        val closed = declared.mods.exists(_.is[Mod.Sealed])
        add(
          declared.name.value,
          declared,
          Shape.Trait,
          closed,
          declared.templ,
          constructorTypes(declared.ctor.paramClauses))(context)
        visitStats(declared.templ.body.stats, context.inside(declared.name.value))
      case o: Defn.Object =>
        add(o.name.value, o, Shape.ObjectDef, o.mods.exists(_.is[Mod.Case]), o.templ, Nil)(context)
        visitStats(o.templ.body.stats, context.inside(o.name.value))
      case g: Defn.Given =>
        // `given Name: T with { ... }` is an object implementing T; an unnamed one is read as an anonymous instance
        add(g.name.value, g, Shape.ObjectDef, false, g.templ, Nil)(context)
        visitStats(g.templ.body.stats, if (g.name.value.isEmpty) context else context.inside(g.name.value))
      case n: Term.NewAnonymous =>
        add("", n, Shape.Anonymous, false, n.templ, Nil)(context)
        visitStats(n.templ.body.stats, context)
      case e: Defn.Enum =>
        e.templ.children.foreach(visit(_, context.inside(e.name.value)))
      case other =>
        other.children.foreach(visit(_, context))
    }
    visit(tree, Context(Vector(), Vector(), Vector()))
    found.result()
  }

  private def typeDef(
      source: Source,
      name: String,
      context: Context,
      at: Tree,
      shape: Shape,
      closed: Boolean,
      templ: Template,
      constructed: Seq[String],
      methods: Seq[MethodMeasures.Method]
  ): TypeDef = {
    val start = at.pos.startLine + 1
    val end = at.pos.endLine + 1
    val stats = templ.body.stats
    val abstractTypes = stats.collect {
      case d: Decl.Def => d.decltpe
      case d: Decl.Val => d.decltpe
    }
    val declared = stats.collect {
      case d: Decl.Def => d.name.value
      case d: Defn.Def => d.name.value
      case d: Decl.Val => d.pats.map(_.syntax).mkString
      case d: Defn.Val => d.pats.map(_.syntax).mkString
    }.toSet
    val helpers = stats.collect {
      case d: Defn.Def if !d.mods.exists(_.is[Mod.Override]) =>
        Helper(d.name.value, d.pos.startLine + 1, d.pos.endLine + 1, tokensOf(d.body))
    }
    def within(m: MethodMeasures.Method): Boolean = m.startLine > start && m.endLine <= end
    val inside =
      methods.filter(m => within(m) && (name.isEmpty || m.owner.split('.').lastOption.contains(name)))
    val over = inside.flatMap(m => passed(m).map(what => OverLimit(m.name, m.startLine, what)))
    val scope = context.pkg ++ context.owners
    val id = if (name.isEmpty) s"${source.path}:$start" else (scope :+ name).mkString(".")
    TypeDef(
      id = id,
      name = name,
      scope = scope,
      path = source.path,
      startLine = start,
      endLine = end,
      shape = shape,
      openness = if (closed) Openness.Closed else Openness.Open,
      production = source.production,
      parents = templ.inits.map(i => typeName(i.tpe)),
      wrapped = constructed ++ abstractTypes.map(typeName),
      abstractMembers = abstractTypes.size,
      declared = declared,
      helpers = helpers,
      overLimit = over,
      imports = context.imports,
      defs = stats.count(_.is[Defn.Def]),
      logic = logicPlaces(templ),
      pointBlocks = if (source.production) Nil else pointBlocks(templ)
    )
  }

  /** The infix operators that build data rather than compute: a map entry's arrow, a list's cons. */
  private val DataOperators = Set("->", "→", "::", "+:", ":+")

  /** The places where a body holds LOGIC, by its structure, each the token that makes it logic: a branch (`if`, the
    * `match` keyword, a partial function's brace and each case, `try`), a loop (`while`, `do`, `for`), or a computation
    * (the operator of an infix call other than the data-building ones: `+`, `==`, `&&`, `contains`, ...). A body of
    * literals, constructor calls, references and `???` -- a stub returning canned answers, or a constructor header
    * handing its parameters on -- holds none. Places, not lines: a clone whose run of tokens starts with the last token
    * of a line holding logic (the `)` closing `.map(_ > 0)`) and goes on through a method's signature holds none (lane
    * qm1, Paweł 2026-12-15: a match that is only a signature is no copy of logic).
    */
  def logicPlaces(body: Tree): Seq[Place] = body
    .collect {
      case m: Term.Match => placeOf(m.tokens.find(_.is[Token.KwMatch]).fold(m.pos)(_.pos))
      case t @ (_: Term.If | _: Term.Try | _: Term.TryWithHandler | _: Term.PartialFunction | _: Term.While |
          _: Term.Do | _: Term.For | _: Term.ForYield | _: Case) =>
        placeOf(t.pos)
      case i: Term.ApplyInfix if !DataOperators(i.op.value) => placeOf(i.op.pos)
    }
    .distinct
    .sortBy(p => (p.line, p.column))

  private def placeOf(pos: scala.meta.inputs.Position): Place = Place(pos.startLine + 1, pos.startColumn + 1)

  /** The marker of the assertions a test exists to make (org.example.testkit.ThePoint.thePoint). */
  val PointMarker = "thePoint"

  /** The infix matchers an assertion statement is written with (`x shouldBe y`, `xs should contain(y)`). */
  private val MatcherWords =
    Set("shouldBe", "should", "shouldEqual", "shouldNot", "shouldNotBe", "must", "mustBe", "mustEqual", "mustNot")

  /** The calls an assertion statement is written with (`assert(...)`, `intercept[T](...)`). */
  private val AssertionCalls = Set("assert", "assertResult", "fail", "intercept", "assertThrows")

  /** The lines (1-based) of the ASSERTION statements inside each `thePoint { ... }` block of a test member, one
    * sequence a block: the point of its test, which stays inline and is no copy between members (Paweł, 2026-12-15). A
    * statement there that is no assertion (setup, an action) still counts, so the marker cannot hide copied code; an
    * assertion outside it counts, so a secondary check repeated across tests may be extracted; and a block copied from
    * another test's marked block counts ([[repeatedPoints]]). Read in test sources only: a production member has no
    * test point, and the marker there has no effect. Where a marker may stand is [[PointMarkers]]' rule.
    */
  def pointBlocks(body: Tree): Seq[Seq[Int]] =
    body
      .collect {
        case marked: Term.Apply if isPointMarker(marked) =>
          marked.argClause.values.flatMap(statementsOf).filter(isAssertion).flatMap(lines).distinct.sorted
      }
      .filter(_.nonEmpty)

  /** Whether a call is the point marker, `thePoint { ... }`. */
  def isPointMarker(call: Term.Apply): Boolean = calledName(call.fun).contains(PointMarker)

  private def statementsOf(argument: Tree): Seq[Tree] = argument match {
    case block: Term.Block => block.stats
    case other: Tree       => Seq(other)
  }

  private def lines(t: Tree): Seq[Int] = (t.pos.startLine + 1) to (t.pos.endLine + 1)

  /** Whether a statement asserts: an infix matcher, an assertion call, or one of them applied further (`... should
    * be(x)`, `intercept[T](f()).getMessage shouldBe m`).
    */
  private def isAssertion(statement: Tree): Boolean = statement match {
    case infix: Term.ApplyInfix => MatcherWords(infix.op.value) || isAssertion(infix.lhs)
    case call: Term.Apply       => calledName(call.fun).exists(AssertionCalls) || isAssertion(call.fun)
    case typed: Term.ApplyType  => calledName(typed.fun).exists(AssertionCalls)
    case select: Term.Select    => isAssertion(select.qual)
    case _: Tree                => false
  }

  /** The name a call is made by: `f` of `f(...)`, `f[T](...)` and `a.f(...)`. */
  private def calledName(fun: Tree): Option[String] = fun match {
    case name: Term.Name       => Some(name.value)
    case typed: Term.ApplyType => calledName(typed.fun)
    case select: Term.Select   => Some(select.name.value)
    case _: Tree               => None
  }

  /** The method limits a family member's method is held to: the complexity and length ones, not inner-defs. */
  private val MemberLimits: Seq[(String, MethodMeasures.Method => Int)] =
    Seq("cognitive" -> (_.cognitive), "cyclomatic" -> (_.cyclomatic), "method-lines" -> (_.lines))

  /** What a method passes of the method limits, said as `cognitive 14`; none when it passes none. */
  private def passed(m: MethodMeasures.Method): Seq[String] =
    MemberLimits.flatMap { (kind, value) =>
      QualityReport.MethodLimits.toMap.get(kind) match {
        case Some(limit) if value(m) > limit => Seq(s"$kind ${value(m)}")
        case Some(_) | None                  => Nil
      }
    }

  private def constructorTypes(clauses: Seq[Term.ParamClause]): Seq[String] =
    clauses.flatMap(_.values).flatMap(_.decltpe).map(typeName)

  /** A type's name as written, its arguments dropped (`Sender`, `wallet.Sender`, `Store` of `Store[K]`). */
  private def typeName(t: Type): String = t match {
    case a: Type.Apply    => typeName(a.tpe)
    case a: Type.ByName   => typeName(a.tpe)
    case a: Type.Annotate => typeName(a.tpe)
    case other            => other.syntax
  }

  /** What an import statement brings in: `a.b.C` a name, `a.b.*` a package's every name. */
  private def importsOf(stat: Tree): Seq[String] = stat match {
    case i: Import =>
      i.importers.flatMap { importer =>
        val ref = importer.ref.syntax
        importer.importees.collect {
          case n: Importee.Name     => s"$ref.${n.name.value}"
          case _: Importee.Wildcard => s"$ref.*"
          case r: Importee.Rename   => s"$ref.${r.name.value}"
        }
      }
    case _: Tree => Nil
  }

  /** A body's tokens, whitespace and comments left out. */
  private def tokensOf(body: Tree): Seq[String] =
    body.tokens.filterNot(t => t.is[Token.Whitespace] || t.is[Token.Comment]).map(_.text).toSeq

  // ── the families ──

  /** A family: its root abstraction, its bases (abstract types between), and its members (concrete). */
  final case class Family(root: TypeDef, bases: Seq[TypeDef], members: Seq[TypeDef], contract: Set[String])

  /** Where a name resolves among the named types, from a type's scope and imports: the one candidate, or none. */
  final class Resolver(types: Seq[TypeDef]) {
    // an object is never extended: a companion is no candidate
    private val named = types.filter(t => t.name.nonEmpty && t.shape != Shape.ObjectDef)
    private val bySimpleName: Map[String, Seq[TypeDef]] = named.groupBy(_.name)

    def resolve(written: String, from: TypeDef): Option[TypeDef] = {
      val simple = written.split('.').last
      val candidates =
        bySimpleName.getOrElse(simple, Nil).filter(c => c.id == written || c.id.endsWith(s".$written"))
      candidates match {
        case Seq(one) => Some(one)
        case Seq()    => None
        case many     => narrowed(written, from, many)
      }
    }

    /** Among several candidates: the one in the type's own scope (innermost first), else the one its source imports. */
    private def narrowed(written: String, from: TypeDef, many: Seq[TypeDef]): Option[TypeDef] = {
      val head = written.split('.').head
      val scoped = from.scope.indices.reverse.iterator
        .map(n => from.scope.take(n + 1).mkString("."))
        .map(prefix => many.filter(_.id == s"$prefix.$written"))
        .find(_.nonEmpty)
      def importedBy(c: TypeDef, i: String): Boolean =
        (i.endsWith(s".$head") && c.id == i.stripSuffix(s".$head") + s".$written") ||
          (i.endsWith(".*") && c.id == s"${i.stripSuffix(".*")}.$written")
      val imported = many.filter(c => from.imports.exists(importedBy(c, _)))
      scoped.orElse(Some(imported).filter(_.nonEmpty)) match {
        case Some(Seq(one)) => Some(one)
        case Some(_) | None => None
      }
    }
  }

  /** Every family among the types: each open abstraction declaring an abstract member that reaches no other such
    * abstraction (a sub-abstraction folds into the topmost one's family), with every type reaching it.
    */
  def families(types: Seq[TypeDef]): Seq[Family] = {
    val resolver = new Resolver(types)
    val parents: Map[TypeDef, Seq[TypeDef]] =
      types.map(t => t -> t.parents.flatMap(resolver.resolve(_, t)).filterNot(_ == t)).toMap
    val children: Map[TypeDef, Seq[TypeDef]] =
      parents.toSeq.flatMap((child, ps) => ps.map(_ -> child)).groupMap(_._1)(_._2)
    def isRoot(t: TypeDef): Boolean = t.shape.isAbstract && t.openness == Openness.Open && t.abstractMembers > 0
    def reach(start: TypeDef, step: TypeDef => Seq[TypeDef]): Set[TypeDef] = {
      @annotation.tailrec
      def walk(frontier: List[TypeDef], seen: Set[TypeDef]): Set[TypeDef] = frontier match {
        case Nil          => seen
        case next :: rest =>
          val more = step(next).filterNot(seen)
          walk(more.toList ::: rest, seen ++ more)
      }
      walk(List(start), Set(start))
    }
    def ancestors(t: TypeDef): Set[TypeDef] = reach(t, parents.getOrElse(_, Nil)) - t
    def descendants(t: TypeDef): Seq[TypeDef] =
      reach(t, children.getOrElse(_, Nil)).toSeq.sortBy(d => (d.path, d.startLine))
    val all = types
      .filter(t => isRoot(t) && !ancestors(t).exists(isRoot))
      .map { root =>
        val below = descendants(root).filterNot(_ == root)
        val bases = below.filter(_.shape.isAbstract)
        // what the family declares: the root's, its bases' and every type above them (a member implementing an
        // abstract def needs no `override`)
        val contract = (root +: bases).flatMap(b => ancestors(b) + b).flatMap(_.declared).toSet
        Family(root, bases, below.filterNot(_.shape.isAbstract), contract)
      }
      .filterNot(isRegistry)
      .sortBy(_.root.id)
    folded(all)
  }

  /** A REGISTRY is no family: most of its members ([[RegistryShare]]) hold no def -- a roster of objects, a set of
    * cases -- values listed under one type, not implementations of a behaviour.
    */
  def isRegistry(f: Family): Boolean =
    f.members.nonEmpty && f.members.count(_.defs == 0) >= RegistryShare * f.members.size

  /** The share of def-less members making a family a registry. */
  val RegistryShare = 0.8

  /** The share of a family's members another family must hold to be the same family. */
  val SameMembers = 0.9

  /** One family under several roots (a queue implementing Consumer and Producer alike) is one family: a family is
    * folded into another (the larger, ties by root) holding at least [[SameMembers]] of its members while it holds as
    * many of the other's; the root folded is kept as one of its bases.
    */
  private def folded(all: Seq[Family]): Seq[Family] = {
    def ids(f: Family): Set[String] = f.members.map(_.id).toSet
    def same(a: Family, b: Family): Boolean = {
      val (x, y) = (ids(a), ids(b))
      val shared = (x & y).size
      x.nonEmpty && y.nonEmpty && shared >= SameMembers * x.size && shared >= SameMembers * y.size
    }
    val order = all.sortBy(f => (-f.members.size, f.root.id))
    order
      .foldLeft(Vector[Family]()) { (kept, f) =>
        kept.indexWhere(same(_, f)) match {
          case -1 => kept :+ f
          case at =>
            val into = kept(at)
            val known = (into.bases ++ into.members).toSet
            kept.updated(
              at,
              into.copy(
                bases = into.bases ++ (f.root +: f.bases).filterNot(known),
                members = into.members ++ f.members.filterNot(known),
                contract = into.contract ++ f.contract
              )
            )
        }
      }
      .sortBy(_.root.id)
  }

  // ── measuring a family ──

  /** One copy of a clone in a member: where its first token starts, where its last one ends (exclusive), and the lines
    * CPD read blank in it (its test points, [[pointBlocks]]).
    */
  final case class MemberCopy(member: TypeDef, from: Place, until: Place, skipped: Set[Int]) {
    def startLine: Int = from.line
    def endLine: Int = until.line

    /** Whether a token making the member's logic ([[logicPlaces]]) is one of the copy's tokens: a skipped line's logic
      * is none of them.
      */
    def holdsLogic: Boolean =
      member.logic.exists(p => !skipped(p.line) && !p.isBefore(from) && p.isBefore(until))
  }

  /** One clone between members: its tokens and the members it spans (each with its copy). CPD cuts one copied region
    * into several groups where the copy was edited, so the groups spanning the same members are one clone ([[merged]]).
    */
  final case class SharedClone(tokens: Int, copies: Seq[MemberCopy]) {
    def members: Seq[TypeDef] = copies.map(_.member).distinct

    /** Whether every copy's tokens hold logic ([[MemberCopy.holdsLogic]]): a shared constructor header or signature is
      * a family's common shape, no copy of its logic, also where the run starts on a line that holds some.
      */
    def holdsLogic: Boolean = copies.forall(_.holdsLogic)
  }

  /** The clone groups spanning the same members, each set one clone (its tokens summed, its copies joined). */
  def merged(groups: Seq[SharedClone]): Seq[SharedClone] =
    groups
      .groupBy(_.members.map(_.id).toSet)
      .values
      .map(same => SharedClone(same.map(_.tokens).sum, same.flatMap(_.copies)))
      .toSeq
      .sortBy(c => c.copies.headOption.map(copy => (copy.member.path, copy.startLine)))

  /** One concept written in several members: its normalised name and each member's helper. */
  final case class Concept(name: String, copies: Seq[(TypeDef, Helper)]) {
    def members: Seq[TypeDef] = copies.map(_._1).distinct
  }

  /** One smell shape a test member shares with a production one (a clone group or a concept): a fake re-implementing
    * the real logic. Counted once per shape, however many fakes copy it.
    */
  final case class Drift(shape: String, fakes: Seq[TypeDef], production: Seq[TypeDef])

  /** A family's measure: each component, what lies behind it, and the score. */
  final case class Health(
      family: Family,
      clones: Seq[SharedClone],
      concepts: Seq[Concept],
      bypassing: Seq[TypeDef],
      forwardingBases: Seq[TypeDef],
      overLimit: Seq[(TypeDef, OverLimit)],
      drifting: Seq[Drift],
      wrapping: Seq[TypeDef]
  ) {
    def members: Int = family.members.size
    def production: Int = family.members.count(_.production)
    def scenario: Int = family.members.count(_.scenario)
    def judged: Int = members - scenario
    def cloneCount: Int = clones.size
    def conceptCount: Int = concepts.size
    def drift: Int = drifting.size

    /** The components that are smells, by row kind. */
    def components: Seq[(String, Int)] = Seq(
      "family-clones" -> cloneCount,
      "family-concepts" -> conceptCount,
      "family-bypass" -> bypassing.size,
      "family-over-limit" -> overLimit.size,
      "family-drift" -> drift
    )

    /** Each density component's points: its count times its [[Weights]] (bypass is a share, [[contributions]]). */
    def points: Seq[(String, Int)] =
      components.filterNot(_._1 == "family-bypass").map((kind, n) => kind -> n * Weights(kind))

    /** The family's smell points: 3 x drift + 2 x (clones + concepts) + over-limit. */
    def smell: Int = points.map(_._2).sum

    /** The share of the members wrapping the family's type that bypass its forwarding base (0 with none). */
    def bypassShare: Double = if (wrapping.isEmpty) 0.0 else bypassing.size.toDouble / wrapping.size

    /** What each component adds to the score: a density component its points per [[PerMembers]] judged members (a
      * family smaller than [[DensityFloor]] read as that large); bypass its SHARE times [[BypassWeight]].
      */
    def contributions: Seq[(String, Double)] =
      ("family-bypass" -> BypassWeight * bypassShare) +:
        points.map((kind, p) => kind -> p.toDouble * PerMembers / math.max(judged, DensityFloor))

    /** The score: the contributions summed, rounded. */
    def score: Int = math.round(contributions.map(_._2).sum).toInt

    /** The component adding the most to the score; none when the family has no smell. */
    def dominant: Option[String] =
      contributions.filter(_._2 > 0).sortBy((kind, c) => (-c, ComponentOrder.indexOf(kind))).headOption.map(_._1)
  }

  /** The components in the order a tie between them is broken (as the earlier tool lists them). */
  private val ComponentOrder =
    Seq("family-clones", "family-concepts", "family-over-limit", "family-drift", "family-bypass")

  /** What a family whose every wrapper bypasses its forwarding base adds to its score: at the score limit, not past it.
    */
  val BypassWeight = 20.0

  /** Each component's weight in the smell: drift most (tests pass while the real code is broken), then a shape written
    * twice, then a method past a limit (already held one by one).
    */
  val Weights: Map[String, Int] =
    Map("family-drift" -> 3, "family-clones" -> 2, "family-concepts" -> 2, "family-over-limit" -> 1)

  /** The score is the smell per this many judged members. */
  val PerMembers = 100

  /** A family is read as at least this many judged members, so a small one's few shapes are not magnified. */
  val DensityFloor = 10

  /** The family's measure. `clonesOf` finds the clone groups among the members' texts (`name -> text`, every other line
    * blank). Scenario-data members are left out of the clones and the concepts.
    */
  def health(
      family: Family,
      sources: Map[String, String],
      clonesOf: Seq[(String, String)] => Seq[Clones.Group]): Health = {
    val types = family.bases ++ family.members.filterNot(_.scenario)
    val outermost = types.filterNot(nestedInAnother(_, types))
    val repeated = repeatedPoints(outermost, sources, clonesOf)
    // CPD reads a `.scala` name only: each type's text goes in as `<n>.scala`, read back by its number
    val read = outermost.flatMap { t =>
      val skipped = t.pointLines -- repeated.getOrElse(t, Set())
      sources.get(t.path).map(text => (t, skipped, spanned(text, t.startLine, t.endLine, skipped)))
    }
    val byName = read.zipWithIndex.map { case ((t, skipped, _), n) => s"$n.scala" -> (t, skipped) }.toMap
    val groups = clonesOf(read.zipWithIndex.map { case ((_, _, text), n) => s"$n.scala" -> text })
      .map(g =>
        SharedClone(
          g.tokens,
          g.copies.map { c =>
            val (member, skipped) = byName(c.path)
            MemberCopy(member, Place(c.startLine, c.startColumn), Place(c.endLine, c.endColumn), skipped)
          }
        ))
      .filter(c => c.members.size > 1 && c.holdsLogic)
    val clones = merged(groups)
    val concepts = conceptsOf(types, family.contract)
    val forwarding = family.bases.filter(b => wraps(b, family))
    val forwarded = forwarding.flatMap(b => descendantsWithin(b, family)).toSet
    val wrapping = if (forwarding.isEmpty) Nil else family.members.filter(m => wraps(m, family))
    val bypassing = wrapping.filterNot(forwarded)
    val over = family.members.flatMap(m => m.overLimit.map(m -> _))
    Health(family, clones, concepts, bypassing, forwarding, over, driftOf(clones, concepts), wrapping)
  }

  /** A TEST'S POINT IS ITS OWN (Paweł, 2026-12-15): the lines of a marked block ([[pointBlocks]]) that CPD
    * finds, at [[CloneTokens]], copied in another marked block of the family's types still count, so the marker never
    * hides a point two tests make alike. Each block is read alone (as `<n>.scala`, its other lines blank), so a run
    * never joins the end of one block to the start of the next. No marked block, no CPD run.
    */
  private def repeatedPoints(
      types: Seq[TypeDef],
      sources: Map[String, String],
      clonesOf: Seq[(String, String)] => Seq[Clones.Group]): Map[TypeDef, Set[Int]] = {
    val blocks = for {
      t <- types
      text <- sources.get(t.path).toSeq
      block <- t.pointBlocks
    } yield (t, kept(text, block.toSet))
    if (blocks.size < 2) Map()
    else {
      val named = blocks.zipWithIndex.map { case ((t, text), n) => (s"$n.scala", t, text) }
      val owner = named.map((name, t, _) => name -> t).toMap
      clonesOf(named.map((name, _, text) => name -> text))
        .filter(_.copies.map(_.path).distinct.size > 1)
        .flatMap(_.copies.map(c => owner(c.path) -> (c.startLine to c.endLine).toSet))
        .groupMapReduce(_._1)(_._2)(_ ++ _)
    }
  }

  /** The text with every line but `lines` blank (so a clone's lines are the source's). */
  private def kept(text: String, lines: Set[Int]): String =
    text.split("\n", -1).zipWithIndex.map((line, n) => if (lines(n + 1)) line else "").mkString("\n")

  /** A type inside another of the family (an anonymous stub inside a member) is read as part of it, never twice. */
  private def nestedInAnother(t: TypeDef, types: Seq[TypeDef]): Boolean =
    types.exists(o =>
      o != t && o.path == t.path && o.startLine <= t.startLine && t.endLine <= o.endLine &&
        (o.startLine, o.endLine) != (t.startLine, t.endLine))

  /** The text's lines from `start` to `end`, every line before them blank (so a clone's lines are the source's), and
    * the `blank` lines (a test's point, [[pointLines]]) blank too.
    */
  private def spanned(text: String, start: Int, end: Int, blank: Set[Int]): String = {
    val lines = text.split("\n", -1)
    (Seq.fill(start - 1)("") ++ lines
      .slice(start - 1, end)
      .zipWithIndex
      .map((line, n) => if (blank(start + n)) "" else line)).mkString("\n")
  }

  /** Whether a type wraps another of the family: a constructor parameter or an abstract member of a family type. */
  private def wraps(t: TypeDef, family: Family): Boolean = {
    val names = (family.root +: family.bases).flatMap(b => Seq(b.name, b.id)).toSet
    t.wrapped.exists(w => names(w) || names(w.split('.').last))
  }

  /** The family's types reaching `base` (itself included), by their written parents' names. */
  private[quality] def descendantsWithin(base: TypeDef, family: Family): Seq[TypeDef] = {
    val all = family.bases ++ family.members
    @annotation.tailrec
    def walk(frontier: Set[String], found: Set[TypeDef]): Set[TypeDef] = {
      val next = all.filter(t => !found(t) && t.parents.exists(p => frontier(p) || frontier(p.split('.').last)))
      if (next.isEmpty) found
      else walk(frontier ++ next.flatMap(t => Seq(t.name, t.id)).filter(_.nonEmpty), found ++ next)
    }
    walk(Set(base.name, base.id), Set(base)).toSeq
  }

  /** A helper's normalised name: lowercase letters and digits only (`isOverload`, `is_overload` and `IsOverload` are
    * one).
    */
  def normalised(name: String): String = name.toLowerCase(java.util.Locale.ROOT).filter(_.isLetterOrDigit)

  /** The concepts written in two members or more: a helper of a name the contract does not declare, long enough and
    * holding logic ([[logicPlaces]]), its body similar to another member's helper of that name.
    */
  def conceptsOf(types: Seq[TypeDef], contract: Set[String]): Seq[Concept] = {
    val helpers = for {
      t <- types
      h <- t.helpers
      if h.tokens.size >= HelperTokens && !contract(h.name) && t.logicLines.exists(l => l >= h.line && l <= h.endLine)
    } yield (normalised(h.name), t, h)
    helpers.groupBy(_._1).toSeq.sortBy(_._1).flatMap { (name, all) =>
      val similar = all.filter { (_, t, h) =>
        all.exists((_, other, g) => other != t && similarity(h.tokens, g.tokens) >= Similar)
      }
      if (similar.map(_._2).distinct.size > 1) Some(Concept(name, similar.map((_, t, h) => (t, h)))) else None
    }
  }

  /** Jaccard similarity of two token sequences' bigram sets. */
  def similarity(a: Seq[String], b: Seq[String]): Double = {
    def bigrams(s: Seq[String]): Set[(String, String)] = s.zip(s.drop(1)).toSet
    val (x, y) = (bigrams(a), bigrams(b))
    val union = (x ++ y).size
    if (union == 0) 0.0 else (x & y).size.toDouble / union
  }

  /** Each clone group or concept spanning a test member and a production one: one drift, however many fakes hold it. */
  private def driftOf(clones: Seq[SharedClone], concepts: Seq[Concept]): Seq[Drift] = {
    val shapes =
      clones.map(c => s"clone of ${c.tokens} tokens" -> c.members) ++
        concepts.map(c => s"concept ${c.name}" -> c.members)
    shapes.flatMap { (shape, members) =>
      val (production, fakes) = members.partition(_.production)
      if (production.nonEmpty && fakes.nonEmpty) Some(Drift(shape, fakes, production)) else None
    }
  }

  /** Whether a family is measured: `minimum` members, or `minimumCloned` when two of them share a clone. */
  def measured(h: Health, limits: Limits): Boolean =
    h.members >= limits.minimum || (h.members >= limits.minimumCloned && h.clones.nonEmpty)

  // ── the rows (the report and the explanation: FamilyReport) ──

  /** The row kinds of the smell components, each with limit 0. */
  val ComponentKinds: Seq[String] =
    Seq("family-clones", "family-concepts", "family-bypass", "family-over-limit", "family-drift")

  /** The limit rows, then EVERY measured family (Paweł, 2026-12-15: every family's score is frozen, so any rise in any
    * family refuses the push): its score, and each smell component with a value. The score limit is what a NEW family
    * may start at: one at or under it is admitted and recorded at its first score, one past it refused.
    */
  def rows(healths: Seq[Health], limits: Limits): Seq[String] =
    Seq(s"limit\tfamily\t${limits.score}") ++ ComponentKinds.map(kind => s"limit\t$kind\t0") ++
      healths.filter(measured(_, limits)).sortBy(_.family.root.id).flatMap { h =>
        s"family\t${h.family.root.id}\t${h.score}" +:
          h.components.filter(_._2 > 0).map((kind, v) => s"$kind\t${h.family.root.id}\t$v")
      }

  /** The measured families past the score limit, by root. */
  def past(healths: Seq[Health], limits: Limits): Seq[Health] =
    healths.filter(h => measured(h, limits) && h.score > limits.score).sortBy(_.family.root.id)

  /** The measured families, worst first: the work list. */
  def ranked(healths: Seq[Health], limits: Limits): Seq[Health] =
    healths.filter(measured(_, limits)).sortBy(h => (-h.score, -h.smell, h.family.root.id))

  /** Every source a family is read from: the production Scala, then the test trees and the test kits' (`test-kit-module` rows). */
  def sources(root: Path, rules: MeasureRules): Seq[Source] =
    QualityReport.productionSources(root, rules).map(s => Source(s.path, s.text, production = true)) ++
      TestClones.testSources(root, rules).map(s => Source(s.path, s.text, production = false))

  /** Each source read, on a pool of one thread a core. */
  def readAll(sources: Seq[Source], sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] = {
    val pool = Executors.newFixedThreadPool(Runtime.getRuntime.availableProcessors)
    try sources.map(s => pool.submit(() => s -> read(s, sql))).map(_.get)
    finally pool.shutdown()
  }

  private val Usage =
    "ratchets.quality.Families --root <repository> [--rows <out>] [--report <markdown out>] [--explain <out>] [--top N]"

  /** The families measured alone (before the ratchet is wired: the calibration run). */
  def main(args: Array[String]): Unit = {
    val options = args.grouped(2).collect { case Array(key, value) => key -> value }.toMap
    if (args.length % 2 != 0 || !options.contains("--root")) throw new IllegalArgumentException(Usage)
    val started = System.nanoTime
    val root = Paths.get(options("--root"))
    val limits = Limits.Default
    val rules = QualityReport.measureRules(root)
    val (healths, unread) = measure(sources(root, rules), readAll(_, rules.knowledge.sql))
    options.get("--rows").foreach(write(_, rows(healths, limits)))
    options.get("--explain").foreach(write(_, FamilyReport.explained(healths, limits)))
    val shown = options.get("--top").flatMap(_.toIntOption).getOrElse(10)
    options.get("--report").foreach(write(_, FamilyReport.report(healths, limits, shown)))
    println(
      s"families: ${healths.size} abstractions, ${ranked(healths, limits).size} families measured, " +
        s"${past(healths, limits).size} past ${limits.score}, ${unread.size} sources unread, " +
        s"${(System.nanoTime - started) / 1000000} ms")
    unread.foreach(error => println(s"unread: $error"))
    FamilyReport.pastLines(healths, limits).foreach(println)
  }

  private def write(path: String, lines: Seq[String]): Unit = {
    val target = Paths.get(path)
    Option(target.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
    Files.write(target, lines.mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8))
  }

  /** Every family of the sources measured; the sources scalameta cannot read are left out and named. */
  def measure(
      sources: Seq[Source],
      parse: Seq[Source] => Seq[(Source, Either[String, Seq[TypeDef]])]): (Seq[Health], Seq[String]) =
    measureWith(parse(sources))

  /** Every family of the sources read, measured, each clone group counted in one family ([[deduplicated]]). */
  def measureWith(all: Seq[(Source, Either[String, Seq[TypeDef]])]): (Seq[Health], Seq[String]) = {
    val types = all.flatMap(_._2.toOption.toSeq.flatten)
    val texts = all.map((s, _) => s.path -> s.text).toMap
    (
      deduplicated(families(types).map(f => health(f, texts, Clones.of(_, CloneTokens)))),
      all.collect { case (_, Left(error)) => error })
  }

  /** The production sources already parsed (QualityReport.measureAll's trees), read as family sources without a second
    * parse.
    */
  def productionRead(
      sources: Seq[QualityReport.SourceFile],
      trees: Map[String, Tree],
      sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] =
    sources.map { s =>
      val source = Source(s.path, s.text, production = true)
      source -> trees.get(s.path).map(tree => typesOf(source, tree, sql)).toRight(s"${s.path}: not parsed")
    }

  /** The test sources (TestClones.testSources) read as family sources, on a pool of one thread a core. */
  def testRead(sources: Seq[QualityReport.SourceFile], sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] =
    readAll(sources.map(s => Source(s.path, s.text, production = false)), sql)

  /** ONE CLONE GROUP, ONE FAMILY (Paweł, 2026-12-15, after the calibration run: VendorClient and
    * VendorAddressBookClient counted the same copies twice). A type implementing two unfolded roots is a member of
    * both families, so a clone between such members is found in each. A group -- the members it spans, as [[merged]]
    * keys it -- is counted in the family holding the most of its copies, a tie going to the root first by name; every
    * other family drops it, and its drift is re-read from what it keeps.
    */
  def deduplicated(healths: Seq[Health]): Seq[Health] = {
    def spanned(c: SharedClone): Set[String] = c.members.map(_.id).toSet
    val owners: Map[Set[String], String] = healths
      .flatMap(h => h.clones.map(c => (spanned(c), c.copies.size, h.family.root.id)))
      .groupBy(_._1)
      .map((group, claims) => group -> claims.minBy((_, copies, root) => (-copies, root))._3)
    healths.map { h =>
      val kept = h.clones.filter(c => owners.get(spanned(c)).contains(h.family.root.id))
      h.copy(clones = kept, drifting = driftOf(kept, h.concepts))
    }
  }
}
