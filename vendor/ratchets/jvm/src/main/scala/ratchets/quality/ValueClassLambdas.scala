package ratchets.quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.inputs.Input
import scala.meta.parsers.{Parse, Parsed}
import scala.meta.transversers.XtensionCollectionLikeUI

/** The lambdas that crash at run time on Scala 3.10.1: `ids.map(id => f(id.value))`, where `id` is a value class
  * (`extends AnyVal`) and `f` is a FUNCTION VALUE, a parameter or a local val whose type is a function. The compiler
  * eta-reduces the lambda to `f` and hands the boxed value class to a function expecting its unwrapped field, so the
  * call throws ClassCastException when it runs. Measured 2026-12-10 (quality/src/test ValueClassShapes, which runs
  * every case on the compiler that builds core and fails when the measurement changes):
  *
  * CRASHES: a lambda `(a, b) => f(a.value, b.value)` (each parameter unwrapped, in order, nothing else in its body) of
  * one or more parameters, typed or not, as an argument or a value; `f.apply(...)` the same; a `for` over one generator
  * (guards allowed after it, earlier generators too) with `yield f(id.value)` or a plain `f(id.value)` body, which is
  * `map`/`foreach` of that lambda; `f` a method parameter, a non-`val` constructor parameter, or a local `val`/`var`.
  * WORKS: `f` a method, a `def`, a member `val` (an object's or class's, a `val` constructor parameter, a case class
  * field); a lambda body of more than the call (`f(id.value).length`, `Some(f(id.value))`, `f(1, id.value)`,
  * `f(id.value)(x)`, a block with a statement before the call); `case ClientId(v) => f(v)`; `u => f(ClientId(u))`; a
  * lambda that is not eta-reducible because an argument is not a bare unwrap of its parameter. BRACES ARE NO CURE:
  * `ids.map { id => f(id.value) }` and `id => { f(id.value) }` work alone but throw when the same file holds an
  * identical lambda without braces (measured 2026-12-10: the compiler seems to share one translation across equal
  * lambdas), so the check reads a block of one expression as the expression.
  *
  * WHAT THE CHECK SEES: a lambda (or `for`) whose whole body is one call, or `.apply`, of a simple name; each argument
  * `<parameter>.<field>`, the fields in order, `<field>` the name of a value class's field anywhere in the sources; the
  * name bound, in the same file, to a parameter or a local `val`/`var` whose declared type is a function (`A => B`,
  * `(A, B) => C`, `FunctionN[...]`, `?=>`, or a type alias to one declared in any source) or whose right-hand side is a
  * lambda.
  *
  * WHAT IT CANNOT SEE: a function value whose type is inferred from a call (`val f = compose(a, b)`), is a generic
  * parameter (`f: F`) or comes from a pattern, another file's type, an import or an inherited member: it reads names
  * and shapes, not types, so it is blind to all of them. It matches a value class by the name of its field, so
  * `f(job.id)` is flagged when `id` is a value class's field name anywhere, whatever `job` is (a false positive is
  * rewritten as a block or a pattern, below; there is none in the sources today). It does not see a value class
  * unwrapped by a method (`id.toUuid`), an opaque type (core has none), a lambda built by macro or generated code, or a
  * function value reached through a shadowing import. The shape is in the test sources too: a crashing assertion helper
  * fails only when it runs.
  *
  * The fix at a hit is the working shape: a pattern (`case ClientId(v) => f(v)`), a block with the unwrap bound first
  * (`{ id => val v = id.value; f(v) }`), `f.compose(_.value)`, or `ids.map(_.value).map(f)`.
  */
object ValueClassLambdas {

  /** One crashing lambda: where it is, and its line. */
  final case class Hit(path: String, line: Int, text: String)

  /** What the sources declare that the check needs before it reads a lambda: the field names of the value classes
    * (`class ClientId(val value: UUID) extends AnyVal`) and the type aliases that are function types.
    */
  final case class Declarations(valueClassFields: Set[String], functionAliases: Set[String], valueClasses: Int)

  /** The vacuity floors' inputs: what was read. */
  final case class Result(hits: Seq[Hit], declarations: Declarations, sources: Int)

  private val FunctionTypeName = "Function([1-9]|1[0-9]|2[0-2])".r

  /** The hits of `sources` (path -> text), in path and line order; a source scalameta cannot parse fails, naming it
    * (one skipped would be a hole in a check that must find none).
    */
  def of(sources: Seq[(String, String)]): Result = {
    val trees = parse(sources)
    val declarations = declared(trees.map(_._2))
    val hits = trees.flatMap { (path, tree) =>
      new Reading(path, declarations).visit(tree, Map.empty)
    }
    Result(hits.sortBy(h => (h.path, h.line)), declarations, trees.size)
  }

  private def parse(sources: Seq[(String, String)]): Seq[(String, Source)] = {
    val parsed = sources.map((path, text) => (path, Parse.parseSource(Input.VirtualFile(path, text), dialects.Scala3)))
    val errors = parsed.collect { case (path, error: Parsed.Error) =>
      s"$path:${error.pos.startLine + 1}: ${error.message}"
    }
    if (errors.nonEmpty)
      throw new IllegalStateException(s"quality: cannot parse ${errors.size} source(s):\n${errors.mkString("\n")}")
    parsed.collect { case (path, Parsed.Success(tree: Source)) => path -> tree }
  }

  private def declared(trees: Seq[Source]): Declarations = {
    val valueClasses = trees.flatMap(_.collect { case c: Defn.Class if c.templ.inits.exists(isAnyVal) => c })
    val fields = valueClasses.flatMap(_.ctor.paramClauses.flatMap(_.values).map(_.name.value)).toSet
    val aliases = trees.flatMap(_.collect { case t: Defn.Type if isFunctionType(t.body, Set.empty) => t.name.value })
    // an alias of an alias is a function type too: close over the one-step names until nothing is added
    val closed = closeOver(trees, aliases.toSet)
    Declarations(fields, closed, valueClasses.size)
  }

  /** `known` plus every alias of a function type or of a known alias; each round adds names and the names are finitely
    * many, so the rounds end.
    */
  @scala.annotation.tailrec
  private def closeOver(trees: Seq[Source], known: Set[String]): Set[String] = {
    val next = known ++ trees.flatMap(_.collect { case t: Defn.Type if isFunctionType(t.body, known) => t.name.value })
    if (next == known) known else closeOver(trees, next)
  }

  private def isAnyVal(init: Init): Boolean = init.tpe match {
    case Type.Name("AnyVal") => true
    case _                   => false
  }

  private def isFunctionType(tpe: Type, aliases: Set[String]): Boolean = tpe match {
    case _: Type.Function | _: Type.ContextFunction => true
    case applied: Type.Apply                        => functionTypeName(applied.tpe)
    case Type.Name(name)                            => aliases.contains(name)
    case _                                          => false
  }

  private def functionTypeName(tpe: Type): Boolean = tpe match {
    case Type.Name(FunctionTypeName(_)) => true
    case _                              => false
  }

  /** The names in scope and whether each is a function value (a parameter or a local val of a function type). */
  private type Scope = Map[String, Boolean]

  /** One source's walk: a scope threaded down, a hit where a lambda has the crashing shape. */
  final private class Reading(path: String, declarations: Declarations) {

    def visit(tree: Tree, scope: Scope): Seq[Hit] = tree match {
      case function: Term.Function =>
        val parameters = function.paramClause.values
        val inner = scope ++ parameters.map(p => p.name.value -> false)
        shapeOf(function, parameters.map(_.name.value), function.body, inner) ++ visit(function.body, inner)
      case f: Term.ForYield => forLoop(f, f.enumsBlock.enums, f.body, scope)
      case f: Term.For      => forLoop(f, f.enumsBlock.enums, f.body, scope)
      case other            => other.children.flatMap(visit(_, innerScope(other, scope)))
    }

    /** The scope a node's children are read in: its own parameters or bindings added to the enclosing one. */
    private def innerScope(tree: Tree, scope: Scope): Scope = tree match {
      case d: Defn.Def       => scope ++ d.paramClauses.flatMap(_.values).map(parameterEntry)
      case c: Defn.Class     => scope ++ c.ctor.paramClauses.flatMap(_.values).map(constructorEntry(c, _))
      case block: Term.Block => scope ++ binders(block.stats, member = false)
      case template: Template => scope ++ binders(template.body.stats, member = true)
      case c: Case           => scope ++ c.pat.collect { case Pat.Var(name) => name.value -> false }
      case _                 => scope
    }

    private def forLoop(loop: Tree, enums: List[Enumerator], body: Term, scope: Scope): Seq[Hit] =
      forShape(loop, enums, body, scope) ++ loop.children.flatMap(visit(_, scopeOf(enums, scope)))

    private def scopeOf(enums: List[Enumerator], scope: Scope): Scope =
      scope ++ enums.flatMap {
        case Enumerator.Generator(pat, _) => pat.collect { case Pat.Var(name) => name.value -> false }
        case Enumerator.Val(pat, _)       => pat.collect { case Pat.Var(name) => name.value -> false }
        case _                            => Nil
      }

    private def parameterEntry(p: Term.Param): (String, Boolean) =
      p.name.value -> p.decltpe.exists(isFunctionType(_, declarations.functionAliases))

    /** A constructor parameter is a function value only while it is a plain parameter: a `val`, or a case class's, is a
      * member, and a member works.
      */
    private def constructorEntry(c: Defn.Class, p: Term.Param): (String, Boolean) = {
      val member = c.mods.exists(_.is[Mod.Case]) || p.mods.exists(m => m.is[Mod.ValParam] || m.is[Mod.VarParam])
      p.name.value -> (!member && parameterEntry(p)._2)
    }

    /** What a block's (local) or template's (member) statements bind: a local `val`/`var` is a function value when its
      * declared type or its right-hand side says so, a member or any `def` or object is not (a member works).
      */
    private def binders(stats: List[Stat], member: Boolean): Seq[(String, Boolean)] = stats.flatMap {
      case v: Defn.Val    => valueEntries(v.pats, v.decltpe, Some(v.rhs), member)
      case v: Defn.Var    => valueEntries(v.pats, v.decltpe, Some(v.body), member)
      case d: Defn.Def    => Seq(d.name.value -> false)
      case o: Defn.Object => Seq(o.name.value -> false)
      case _              => Nil
    }

    private def valueEntries(
        patterns: List[Pat],
        declared: Option[Type],
        right: Option[Term],
        member: Boolean
    ): Seq[(String, Boolean)] = {
      val function =
        !member && (declared.exists(isFunctionType(_, declarations.functionAliases)) || right.exists(isLambda))
      patterns match {
        case List(Pat.Var(name)) => Seq(name.value -> function)
        case other               => other.flatMap(_.collect { case Pat.Var(name) => name.value -> false })
      }
    }

    private def isLambda(term: Term): Boolean = term match {
      case _: Term.Function | _: Term.AnonymousFunction | _: Term.PartialFunction => true
      case Term.Block(List(only: Term))                                           => isLambda(only)
      case _                                                                      => false
    }

    /** A `for` is `map`/`foreach` of a lambda over its last generator, if only guards follow that generator. */
    private def forShape(whole: Tree, enums: List[Enumerator], body: Term, scope: Scope): Seq[Hit] = {
      val lastGenerator = enums.lastIndexWhere(_.is[Enumerator.Generator])
      val rest = if (lastGenerator < 0) Nil else enums.drop(lastGenerator + 1)
      enums.lift(lastGenerator) match {
        case Some(Enumerator.Generator(Pat.Var(name), _)) if rest.forall(_.is[Enumerator.Guard]) =>
          shapeOf(whole, List(name.value), body, scope ++ scopeOf(enums, scope))
        case _ => Nil
      }
    }

    /** A hit when `body` is one call of a function value with each of `parameters` unwrapped, in order. */
    private def shapeOf(lambda: Tree, parameters: List[String], body: Tree, scope: Scope): Seq[Hit] = soleStatement(
      body) match {
      case call: Term.Apply if parameters.nonEmpty && isFunctionValue(call.fun, scope) && unwraps(parameters, call) =>
        Seq(Hit(path, lambda.pos.startLine + 1, lambda.text.linesIterator.next().trim))
      case _ => Nil
    }

    /** A block of one expression is that expression: `id => { f(id.value) }` is `id => f(id.value)` (measured: it
      * crashes whenever an identical lambda without braces is in the file, and works alone, so braces are no cure).
      */
    private def soleStatement(body: Tree): Tree = body match {
      case Term.Block(List(only: Term)) => soleStatement(only)
      case other                        => other
    }

    private def isFunctionValue(callee: Term, scope: Scope): Boolean = callee match {
      case Term.Name(name)                                  => scope.getOrElse(name, false)
      case Term.Select(Term.Name(name), Term.Name("apply")) => scope.getOrElse(name, false)
      case _                                                => false
    }

    private def unwraps(parameters: List[String], call: Term.Apply): Boolean = {
      val arguments = call.argClause.values
      arguments.size == parameters.size && arguments.zip(parameters).forall {
        case (Term.Select(Term.Name(from), Term.Name(field)), parameter) =>
          from == parameter && declarations.valueClassFields.contains(field)
        case _ => false
      }
    }
  }
}
