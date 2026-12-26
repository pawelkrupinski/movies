package ratchets.quality

import ratchets.config.Knowledge
import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.inputs.Input
import scala.meta.parsers.Parse
import scala.meta.tokens.Token

/** Every method's measures, read from a Scala source with scalameta: its COGNITIVE complexity (SonarSource's
  * definition, "Cognitive Complexity", G. Ann Campbell, 2017), its CYCLOMATIC complexity (McCabe), the INNER DEFS it
  * holds and its length in lines.
  *
  * A method is a `def` with a body that no other `def` encloses, and likewise a `val`, `lazy val`, `var` or
  * `given ... =` alias with a right-hand side (named after it; a pattern's names joined with commas; an anonymous given
  * `given`): a lambda-valued val is a function in all but name, and its branches went unmeasured until 2026-11-21. What
  * a method holds (its nested defs, its lambdas, the members of an anonymous class it builds) is folded into it, as
  * Sonar folds nested functions and lambdas: they add NESTING, not methods of their own.
  *
  * Cognitive complexity, Sonar's three rules in Scala's terms:
  *   - a STRUCTURAL increment, +1 plus the nesting level, for each `if` (not an `else if`), `match`, partial-function
  *     literal (`{ case ... }`, a match by another name), `catch`, `while`, `do`, and `for` (with or without `yield`);
  *   - a HYBRID increment, +1 with no nesting, for each `else if` and `else`;
  *   - a FUNDAMENTAL increment, +1, for each SEQUENCE of like boolean operators: `a && b && c` is one, `a && b || c`
  *     two;
  *   - NESTING rises inside the branches of every structure above, and inside each lambda and nested def (which add no
  *     increment of their own).
  * Sonar's recursion and labelled-jump increments are not counted: Scala has no `goto` or labelled `continue`, and a
  * call graph is out of a parser's reach.
  *
  * Cyclomatic complexity: 1, plus one for each `if`, loop, `for`, `case` of a match, partial function or catch (a last
  * unguarded `case _ =>` is the default branch and adds none, as Java's `default:`; nor does a partial function's ONE
  * unguarded irrefutable case, `{ case (a, b) => ... }`, the only path), `case` or `for` guard, and `&&` / `||`.
  *
  * Adapted from the earlier standalone quality module (2026-11-20).
  */
object MethodMeasures {

  /** One method: where it is (`owner` its enclosing classes and objects, dotted), and what it measures. */
  final case class Method(
      owner: String,
      name: String,
      startLine: Int,
      endLine: Int,
      cognitive: Int,
      cyclomatic: Int,
      innerDefs: Int,
      swallowed: Seq[Safety.Finding] = Nil,
      signature: Safety.Signature = Safety.Signature.Empty,
      dispatch: Seq[ThinDispatch.Head] = Nil,
      decisions: Seq[Decision] = Nil,
      operators: Seq[ThinDispatch.Head] = Nil
  ) {
    def qualifiedName: String = if (owner.isEmpty) name else s"$owner.$name"
    def lines: Int = endLine - startLine + 1
  }

  /** One cyclomatic decision of a method: its line and what it is (`if`, `case` -- a match's, a partial function's or a
    * catch's --, `guard`, `loop`, `&&`, `||`, `sql &&`, `sql ||`: one inside a Quill `quote`, a clause the database
    * runs (MixedDecisions.SqlPredicatePrefix), `destructuring case`: the one unguarded irrefutable case of a partial
    * function, `{ case (a, b) => ... }`, which takes a value apart and decides nothing, `sequencing for`: a `for ...
    * yield` over an effect, `for over an option`, `type test case` and `second of two cases`: a two-arm match's or partial function's else,
    * MixedDecisions) -- what bin/ratchet-explain lists for a `mixed` row. A method's cyclomatic complexity is 1 plus
    * their count, a destructuring case left out (one path: it decides nothing, as a last `case _` adds none; v0.41.0),
    * the sql predicates and the last four included, so the complexity ratchet's rows are as before; the `mixed` measure
    * leaves those out too (MixedMethods.counted).
    */
  final case class Decision(line: Int, what: String) derives CanEqual

  /** A partial function of `{ case _: T => true; case _ => false }` and its mirror: a type test, no branch of the
    * program's (MixedDecisions.TypeTestCase).
    */
  private def typeTest(all: Seq[Case]): Boolean = all match {
    case Seq(Case(Pat.Typed(_, _), None, Lit.Boolean(yes)), Case(_: Pat.Wildcard, None, Lit.Boolean(no))) => yes != no
    case _                                                                                                => false
  }

  /** The `what` of a partial function's one unguarded irrefutable case: no decision for the `mixed` measure. */
  val DestructuringCase: String = "destructuring case"

  /** A source's methods, or why it could not be parsed. */
  def of(path: String, text: String, sql: Knowledge.SqlNames = Knowledge.Base.sql): Either[String, Seq[Method]] =
    parse(path, text).map(methods(_, sql))

  /** The trees of `parsed`, by path; a source scalameta cannot read fails `measure`, naming every one (a source left out would
    * be a hole in the ratchet).
    */
  private[quality] def treesOrFail(measure: String, parsed: Seq[(String, Either[String, Source])]): Seq[(String, Source)] = {
    val errors = parsed.collect { case (_, Left(error)) => error }
    if (errors.nonEmpty)
      throw new IllegalStateException(s"$measure: cannot parse ${errors.size} source(s):\n${errors.mkString("\n")}")
    parsed.collect { case (path, Right(tree)) => path -> tree }
  }

  /** A source's tree, or why it could not be parsed. */
  def parse(path: String, text: String): Either[String, Source] =
    Parse
      .parseSource(Input.VirtualFile(path, text), dialects.Scala3)
      .toEither
      .left
      .map(error => s"$path:${error.pos.startLine + 1}: ${error.message}")

  /** The methods of a parsed tree, in source order. */
  def methods(tree: Tree, sql: Knowledge.SqlNames): Seq[Method] = {
    val found = Seq.newBuilder[Method]
    val reading = SourceFacts(MixedDecisions.Declared.in(tree), sql)
    val enums = dataEnums(tree)
    // `fields`: the enclosing class's constructor vals typed by one of the source's data enums (ThinDispatch: the
    // caller's decision)
    def visit(t: Tree, owners: List[String], fields: Set[String]): Unit = t match {
      case d: Defn.Def        => found += measure(d.name.value, d, d.body, owners, reading, fields)
      case v: Defn.Val        => found += measure(patternName(v.pats), v, v.rhs, owners, reading, fields)
      case v: Defn.Var        => found += measure(patternName(v.pats), v, v.body, owners, reading, fields)
      case g: Defn.GivenAlias => found += measure(givenName(g.name), g, g.body, owners, reading, fields)
      case c: Defn.Class      => c.children.foreach(visit(_, c.name.value :: owners, enumFields(c, enums)))
      case other =>
        containerName(other) match {
          case Some(name) => other.children.foreach(visit(_, name :: owners, Set.empty))
          case None       => other.children.foreach(visit(_, owners, fields))
        }
    }
    visit(tree, Nil, Set.empty)
    found.result()
  }

  /** The name a trait, object, enum, given or package object adds to its members' owner. */
  private def containerName(t: Tree): Option[String] = t match {
    case c: Defn.Trait  => Some(c.name.value)
    case c: Defn.Object => Some(c.name.value)
    case c: Defn.Enum   => Some(c.name.value)
    case g: Defn.Given  => Some(givenName(g.name))
    case p: Pkg.Object  => Some(p.name.value)
    case _              => None
  }

  /** The source's DATA ENUMS, by name: each `enum` declaring no method, its cases plain values (`PeriodicLoop.Pacing`). */
  private def dataEnums(tree: Tree): Set[String] = {
    def walk(t: Tree): Seq[String] = t match {
      case e: Defn.Enum if !e.templ.body.stats.exists(_.is[Defn.Def]) => e.name.value +: t.children.flatMap(walk)
      case _                                                                    => t.children.flatMap(walk)
    }
    walk(tree).toSet
  }

  /** A class's constructor vals (never a `var`) whose type is one of `enums` (by its last name: `PeriodicLoop.Pacing` is
    * `Pacing`).
    */
  private def enumFields(c: Defn.Class, enums: Set[String]): Set[String] = {
    def named(t: Type): Option[String] = t match {
      case n: Type.Name   => Some(n.value)
      case s: Type.Select => Some(s.name.value)
      case _              => None
    }
    c.ctor.paramClauses
      .flatMap(_.values)
      .collect {
        case p if !p.mods.exists(_.is[Mod.VarParam]) && p.decltpe.flatMap(named).exists(enums) => p.name.value
      }
      .toSet
  }

  private def givenName(name: Name): String = if (name.value.isEmpty) "given" else name.value

  /** A val's name: the names its pattern binds, `val` for a pattern binding none. */
  private def patternName(patterns: Seq[Pat]): String = {
    def bound(t: Tree): Seq[String] = t match {
      case v: Pat.Var => Seq(v.name.value)
      case other      => other.children.flatMap(bound)
    }
    Some(patterns.flatMap(bound).mkString(",")).filter(_.nonEmpty).getOrElse("val")
  }

  /** What a source is read with: the names it declares and the SQL names its repositories use. */
  private final case class SourceFacts(declared: MixedDecisions.Declared, sql: Knowledge.SqlNames)

  private def measure(
      name: String,
      definition: Tree,
      body: Tree,
      owners: List[String],
      reading: SourceFacts,
      enumFields: Set[String]): Method = {
    val score = new Score(MixedDecisions.in(definition, reading.declared), reading.sql)
    score.walk(body, 0)
    Method(
      owners.reverse.mkString("."),
      name,
      definition.pos.startLine + 1,
      definition.pos.endLine + 1,
      score.cognitive,
      1 + score.decisions.count(_.what != DestructuringCase),
      score.innerDefs,
      Safety.swallowed(body),
      definition match {
        case d: Defn.Def => Safety.signatureOf(d)
        case _           => Safety.Signature.Empty
      },
      ThinDispatch.of(parameters(definition), body, enumFields),
      score.decisions.toSeq,
      ThinDispatch.operators(body)
    )
  }

  private def parameters(definition: Tree): Set[String] = definition match {
    case d: Defn.Def => d.paramClauses.flatMap(_.values).map(_.name.value).toSet
    case _           => Set.empty
  }

  private[quality] val LogicalOperators = Set("&&", "||")

  /** The walk over one method's body: its three counts. */
  final private class Score(comprehensions: MixedDecisions.Reading, sql: Knowledge.SqlNames) {
    var cognitive = 0
    val decisions = scala.collection.mutable.ArrayBuffer.empty[Decision]
    private def decide(at: Tree, what: String): Unit = decisions += Decision(at.pos.startLine + 1, what)
    var innerDefs = 0
    private var templateDepth = 0

    /** Whether the walk is inside an SQL `quote` (a `sql-quote` row of a profile, as Quill's) (or a lambda lifting a value) and not inside a `lift` of it: a `&&`
      * here is SQL.
      */
    private var inQuote = false

    private def isCall(fun: Term, names: Set[String]): Boolean = fun match {
      case Term.Name(name) => names(name)
      case _               => false
    }

    /** A lambda whose body lifts a value (`lift(..)`) is a quoted one even where the `quote` is out of sight
      * (`oldest(refunds.filter(row => row.status == lift(s) && ..), limit)`: the helper quotes it): a lift is only
      * valid in a quote, so the lambda is SQL.
      */
    private def lambdaBody(body: Tree, nesting: Int): Unit =
      if (!inQuote && lifts(body))
        walkWithQuote(Seq(body), nesting, quoted = true)
      else walk(body, nesting)

    private def lifts(t: Tree): Boolean = t match {
      case a: Term.Apply if isLift(a.fun) => true
      case other                          => other.children.exists(lifts)
    }

    private def isLift(fun: Term): Boolean = isCall(fun, sql.lift)

    private def walkWithQuote(args: Seq[Tree], nesting: Int, quoted: Boolean): Unit = {
      val outer = inQuote
      inQuote = quoted
      try args.foreach(walk(_, nesting))
      finally inQuote = outer
    }

    /** One node: the branching kinds first, every other kind handed down the chain of [[loops]], [[calls]], [[functions]]. */
    def walk(t: Tree, nesting: Int): Unit = t match {
      case i: Term.If    => ifChain(i, nesting, elseIf = false)
      case m: Term.Match =>
        structural(nesting)
        walk(m.expr, nesting)
        cases(m.casesBlock.cases, nesting + 1, twoArmLabel(MixedDecisions.twoArms(m.casesBlock.cases)))
      case pf: Term.PartialFunction =>
        structural(nesting)
        partialFunction(pf.cases, nesting + 1)
      case tr: Term.Try =>
        walk(tr.expr, nesting)
        tr.catchClause.foreach { block =>
          structural(nesting)
          cases(block.cases, nesting + 1, _ => "case")
        }
        tr.finallyp.foreach(walk(_, nesting))
      case tr: Term.TryWithHandler =>
        walk(tr.expr, nesting)
        structural(nesting)
        walk(tr.catchp, nesting + 1)
        tr.finallyp.foreach(walk(_, nesting))
      case other => loops(other, nesting)
    }

    private def loops(t: Tree, nesting: Int): Unit = t match {
      case w: Term.While =>
        loop(w, nesting)
        walk(w.expr, nesting)
        walk(w.body, nesting + 1)
      case d: Term.Do =>
        loop(d, nesting)
        walk(d.body, nesting + 1)
        walk(d.expr, nesting)
      case f: Term.For =>
        if (comprehensions.single(f)) {
          structural(nesting)
          decide(f, MixedDecisions.OptionalFor)
        } else loop(f, nesting)
        f.enumsBlock.enums.foreach(walk(_, nesting))
        walk(f.body, nesting + 1)
      case f: Term.ForYield =>
        if (comprehensions.sequences(f)) {
          structural(nesting)
          decide(f, MixedDecisions.SequencingFor)
        } else loop(f, nesting)
        f.enumsBlock.enums.foreach(walk(_, nesting))
        walk(f.body, nesting + 1)
      case g: Enumerator.Guard =>
        decide(g, "guard")
        walk(g.cond, nesting)
      case other => calls(other, nesting)
    }

    private def calls(t: Tree, nesting: Int): Unit = t match {
      case a: Term.Apply if isCall(a.fun, sql.quote) =>
        walk(a.fun, nesting)
        walkWithQuote(a.argClause.values, nesting, quoted = true)
      case a: Term.Apply if isLift(a.fun) =>
        walkWithQuote(a.argClause.values, nesting, quoted = false)
      case op: Term.ApplyInfix if LogicalOperators(op.op.value) => logical(op, nesting)
      case other                                                => functions(other, nesting)
    }

    private def functions(t: Tree, nesting: Int): Unit = t match {
      case f: Term.Function          => lambdaBody(f.body, nesting + 1)
      case f: Term.ContextFunction   => walk(f.body, nesting + 1)
      case f: Term.PolyFunction      => walk(f.body, nesting + 1)
      case f: Term.AnonymousFunction => lambdaBody(f.body, nesting + 1)
      case d: Defn.Def               =>
        if (templateDepth == 0) innerDefs += 1
        walk(d.body, nesting + 1)
      case tpl: Template =>
        templateDepth += 1
        tpl.children.foreach(walk(_, nesting))
        templateDepth -= 1
      case other => other.children.foreach(walk(_, nesting))
    }

    private def structural(nesting: Int): Unit = cognitive += 1 + nesting

    private def loop(at: Tree, nesting: Int): Unit = {
      structural(nesting)
      decide(at, "loop")
    }

    private def ifChain(i: Term.If, nesting: Int, elseIf: Boolean): Unit = {
      cognitive += (if (elseIf) 1 else 1 + nesting)
      decide(i, "if")
      walk(i.cond, nesting)
      walk(i.thenp, nesting + 1)
      i.elsep match {
        case next: Term.If       => ifChain(next, nesting, elseIf = true)
        case other if hasElse(i) =>
          cognitive += 1
          walk(other, nesting + 1)
        case withoutElse => walk(withoutElse, nesting + 1)
      }
    }

    /** Whether the `if` has an `else` in the text (scalameta gives one without it a synthetic `()`). */
    private def hasElse(i: Term.If): Boolean = i.tokens.exists(t => t.is[Token.KwElse] && t.start >= i.thenp.pos.end)

    /** A partial-function literal of ONE unguarded case whose pattern cannot fail (`{ case (a, b) => ... }`). */
    private def isDestructuring(all: Seq[Case]): Boolean = all match {
      case Seq(only) => only.cond.isEmpty && irrefutable(only.pat)
      case _         => false
    }

    private def irrefutable(pat: Pat): Boolean = pat match {
      case _: Pat.Var | _: Pat.Wildcard => true
      case t: Pat.Tuple                 => t.args.forall(irrefutable)
      case t: Pat.Typed                 => irrefutable(t.lhs)
      case _                            => false
    }

    /** A partial-function literal's cases: a destructuring, a type test, or two arms as a match's (v0.41.1). */
    private def partialFunction(all: Seq[Case], nesting: Int): Unit =
      cases(
        all,
        nesting,
        if (isDestructuring(all)) _ => DestructuringCase
        else if (typeTest(all)) _ => MixedDecisions.TypeTestCase
        else twoArmLabel(MixedDecisions.twoArms(all)))

    /** The label of each arm of a match whose arms are two (`twoArms`: the second is the arm that decides) or any other. */
    private def twoArmLabel(twoArms: Boolean): Int => String =
      index => if (twoArms && index == 1) MixedDecisions.TwoArmCase else "case"

    private def cases(all: Seq[Case], nesting: Int, label: Int => String): Unit =
      all.zipWithIndex.foreach { (c, index) =>
        val isDefault = index == all.size - 1 && c.cond.isEmpty && c.pat.is[Pat.Wildcard]
        if (!isDefault) decide(c, label(index))
        c.cond.foreach { guard =>
          decide(guard, "guard")
          walk(guard, nesting)
        }
        walk(c.body, nesting)
      }

    /** A boolean expression: +1 for each sequence of like operators, read left to right; its operands walked. */
    private def logical(root: Term.ApplyInfix, nesting: Int): Unit = {
      val operators = Seq.newBuilder[String]
      def flatten(t: Term): Unit = t match {
        case op: Term.ApplyInfix if LogicalOperators(op.op.value) && op.argClause.values.size == 1 =>
          flatten(op.lhs)
          operators += op.op.value
          decide(op.op, if (inQuote) MixedDecisions.SqlPredicatePrefix + op.op.value else op.op.value)
          op.argClause.values.foreach(flatten)
        case operand => walk(operand, nesting)
      }
      flatten(root)
      val sequence = operators.result()
      cognitive += sequence.indices.count(i => i == 0 || sequence(i) != sequence(i - 1))
    }
  }
}
