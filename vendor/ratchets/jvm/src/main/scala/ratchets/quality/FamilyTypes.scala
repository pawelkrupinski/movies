package ratchets.quality

import ratchets.config.Knowledge

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.tokens.Token
import scala.meta.transversers.XtensionCollectionLikeUI

/** THE TYPE DEFINITIONS A FAMILY IS READ FROM ([[Families]]): a source, each class, trait, object, given or anonymous
  * instance in it with its helpers, over-limit methods and logic places, and the resolution of a parent's name among them.
  */
object FamilyTypes {
  /** A place in a source: its line and column, both 1-based as CPD reports them. */
  final case class Place(line: Int, column: Int) {
    def isBefore(other: Place): Boolean = line < other.line || (line == other.line && column < other.column)
  }

  /** A source to read: its repository path, text and whether it ships. */
  final case class Source(path: String, text: String, production: Boolean)

  /** What a type definition is. */
  enum Shape derives CanEqual {
    case Trait, AbstractClass, ConcreteClass, ObjectDef, Anonymous

    def isAbstract: Boolean = this == Trait || this == AbstractClass
  }

  /** A helper def of a type: its name, first and last line and body tokens. */
  final case class Helper(name: String, line: Int, endLine: Int, tokens: Seq[String])

  /** One method of a type past a method limit: its name, line and what it passes. */
  final case class OverLimit(name: String, line: Int, what: String)

  /** Whether a type is open to implementations: a sealed hierarchy or a case class is a closed data shape. */
  enum Openness derives CanEqual {
    case Open, Closed
  }

  /** Which tree a type is read from: the production code, or a test source (a spec, a test kit). */
  enum Origin derives CanEqual {
    case Production, Test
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
      origin: Origin,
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
  ) derives CanEqual {
    def where: String = s"$path:$startLine"

    def production: Boolean = origin == Origin.Production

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

  /** The type definitions of a parsed source. */
  def typesOf(source: Source, tree: Tree, sql: Knowledge.SqlNames): Seq[TypeDef] =
    new TypeReader(source, MethodMeasures.methods(tree, sql)).typesOf(tree)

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
      case m: Term.Match => m.tokens.find(_.is[Token.KwMatch]).toSeq.map(keyword => placeOf(keyword.pos))
      case t @ (_: Term.If | _: Term.Try | _: Term.TryWithHandler | _: Term.PartialFunction | _: Term.While |
          _: Term.Do | _: Term.For | _: Term.ForYield | _: Case) =>
        Seq(placeOf(t.pos))
      case i: Term.ApplyInfix if !DataOperators(i.op.value) => Seq(placeOf(i.op.pos))
    }
    .flatten
    .distinct
    .sortBy(p => (p.line, p.column))

  private def placeOf(pos: scala.meta.inputs.Position): Place = Place(pos.startLine + 1, pos.startColumn + 1)

  /** The marker of the assertions a test exists to make (org.example.testkit.ThePoint.thePoint). */
  val PointMarker: String = "thePoint"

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

  /** Where a name resolves among the named types, from a type's scope and imports: the one candidate, or none. */
  final class Resolver(types: Seq[TypeDef]) {
    // an object is never extended: a companion is no candidate
    private val named = types.filter(t => t.name.nonEmpty && t.shape != Shape.ObjectDef)
    private val bySimpleName: Map[String, Seq[TypeDef]] = named.groupBy(_.name)

    def resolve(written: String, from: TypeDef): Option[TypeDef] = {
      val simple = written.substring(written.lastIndexOf('.') + 1)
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
      val head = written.takeWhile(_ != '.')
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
}
