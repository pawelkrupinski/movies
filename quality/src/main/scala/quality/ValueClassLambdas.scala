package quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.transversers.XtensionCollectionLikeUI

/**
 * THE VALUE-CLASS LAMBDAS (the owner, 2026-12-17, adopted from a sibling repository's measure; CLAUDE.md, "Typed ids, not
 * strings"): the lambdas that crash at run time on Scala 3.10.1 -- `ids.map(id => f(id.value))`, where `id` is a value class
 * (`extends AnyVal`) and `f` a FUNCTION VALUE (a parameter or a local val of a function type). The compiler eta-reduces the
 * lambda to `f` and hands the boxed value class to a function expecting its unwrapped field: ClassCastException when it runs.
 * quality's ValueClassShapes holds every shape below as code that runs, and ValueClassLambdasSpec fails when the compiler and
 * this reading part ways.
 *
 * CRASHES: a lambda `(a, b) => f(a.value, b.value)` (each parameter unwrapped, in order, nothing else in its body), typed or
 * not; `f.apply(...)` the same; a `for` whose last generator only guards follow, with `yield f(id.value)` or a plain
 * `f(id.value)` body; `f` a method parameter, a plain (non-`val`) constructor parameter, or a local `val` / `var`. A block of
 * one expression is that expression (braces are no cure: an identical lambda without them elsewhere in the file shares its
 * translation).
 * WORKS: `f` a method, a member `val` (an object's or class's, a `val` constructor parameter, a case class field); a body of
 * more than the call (`f(id.value).length`, `Some(f(id.value))`, a block binding the unwrap first); a pattern
 * (`case Weight(v) => f(v)`); an argument that is not a bare unwrap of its parameter.
 *
 * WHAT IT CANNOT SEE: it reads names and shapes, not types. A function value whose type is inferred from a call, a generic
 * parameter, an inherited member or another file's val is not one to it. A value class is matched by its FIELD NAME, so
 * `f(id.value)` over an OPAQUE id (whose `.value` is an extension, and which never crashes) counts too, unless the lambda's
 * parameter is typed with a type the sources declare opaque (by its own ascription, or by the function type the `val` it is
 * the value of declares). The fix is the rule's ONE FORM -- the value class made an opaque
 * type -- or the working shape at the site.
 *
 *   limit               value-class-lambda 0
 *   value-class-lambda  <path>, its crashing lambdas (each Scala source: ListIdioms.sources, the shapes file aside)
 */
object ValueClassLambdas {

  val Kind = "value-class-lambda"

  /** The crashing shapes held as running code (ValueClassLambdasSpec): they are the shape on purpose, so never measured. */
  val ShapesPath: String = "quality/src/test/scala/quality/valueclassshapes/ValueClassShapes.scala"

  /** What every source declares that a lambda's reading needs: the value classes' field names, the function-type aliases,
   *  and the opaque types' names (a lambda parameter typed with one is no value class). */
  final case class Declarations(valueClassFields: Set[String], functionAliases: Set[String], opaqueTypes: Set[String])

  private val FunctionTypeName = "Function([1-9]|1[0-9]|2[0-2])".r

  /** Each source's crashing lambdas, keyed by its path (only sources with one). */
  def of(trees: Seq[(String, Tree)]): Map[String, Seq[Safety.Finding]] = {
    val declarations = declared(trees.map(_._2))
    trees.filterNot(_._1 == ShapesPath)
      .map { case (path, tree) => path -> new Reading(declarations, expectedParameters(tree)).visit(tree, Map.empty).sortBy(_.line) }
      .filter(_._2.nonEmpty).toMap
  }

  /** The rows: the limit, then each source with a crashing lambda and how many. */
  def rows(found: Map[String, Seq[Safety.Finding]]): Seq[String] = SafetyRows.perSource(Kind, found)

  /** One line a crashing lambda (scripts/ratchet-explain). */
  def explained(found: Map[String, Seq[Safety.Finding]]): Seq[String] = SafetyRows.perSourceExplained(Kind, found)

  def declared(trees: Seq[Tree]): Declarations = {
    val valueClasses = trees.flatMap(_.collect { case c: Defn.Class if c.templ.inits.exists(isAnyVal) => c })
    val fields = valueClasses.flatMap(_.ctor.paramClauses.flatMap(_.values).map(_.name.value)).toSet
    val opaque = trees.flatMap(_.collect { case t: Defn.Type if t.mods.exists(_.is[Mod.Opaque]) => t.name.value }).toSet
    def aliases(known: Set[String]): Set[String] =
      trees.flatMap(_.collect { case t: Defn.Type if isFunctionType(t.body, known) => t.name.value }).toSet
    // an alias of an alias is a function type too: close over the names until nothing is added
    val closed = Iterator.iterate(aliases(Set.empty))(known => known ++ aliases(known)).sliding(2)
      .collectFirst { case Seq(a, b) if a == b => a }.getOrElse(Set.empty)
    Declarations(fields, closed, opaque)
  }

  /** The parameter types a lambda takes from the function type its `val` / `var` / `def` declares (`val f: FilmId => Int =
   *  id => g(id.value)`), keyed by the lambda's start: an untyped parameter's type when the declaration names it. */
  private def expectedParameters(tree: Tree): Map[Int, List[Type]] = {
    def typed(declared: Option[Type], right: Term): Option[(Int, List[Type])] = (declared, right) match {
      case (Some(function: Type.Function), lambda: Term.Function) => Some(lambda.pos.start -> function.paramClause.values.collect { case t: Type => t })
      case _                                                       => None
    }
    tree.collect {
      case v: Defn.Val => typed(v.decltpe, v.rhs)
      case v: Defn.Var => typed(v.decltpe, v.body)
      case d: Defn.Def => typed(d.decltpe, d.body)
    }.flatten.toMap
  }

  private def isAnyVal(init: Init): Boolean = init.tpe match {
    case Type.Name("AnyVal") => true
    case _                   => false
  }

  private def isFunctionType(tpe: Type, aliases: Set[String]): Boolean = tpe match {
    case _: Type.Function | _: Type.ContextFunction => true
    case applied: Type.Apply                        => applied.tpe match {
        case Type.Name(FunctionTypeName(_)) => true
        case _                              => false
      }
    case Type.Name(name)                            => aliases.contains(name)
    case _                                          => false
  }

  /** The names in scope, and whether each is a function value (a parameter or a local val of a function type). */
  private type Scope = Map[String, Boolean]

  /** One source's walk: a scope threaded down, a finding where a lambda has the crashing shape. */
  final private class Reading(declarations: Declarations, expected: Map[Int, List[Type]]) {

    def visit(tree: Tree, scope: Scope): Seq[Safety.Finding] = tree match {
      case function: Term.Function =>
        val parameters = function.paramClause.values
        val inner = scope ++ parameters.map(p => p.name.value -> false)
        val types = expected.getOrElse(function.pos.start, Nil)
        val unwrappable = parameters.zipWithIndex
          .filterNot { case (p, i) => p.decltpe.orElse(types.lift(i)).exists(opaque) }.map(_._1.name.value)
        (if (unwrappable.size == parameters.size) shapeOf(function, unwrappable, function.body, inner) else Nil) ++
          visit(function.body, inner)
      case d: Defn.Def =>
        val inner = scope ++ d.paramClauses.flatMap(_.values).map(parameterEntry)
        d.children.flatMap(visit(_, inner))
      case c: Defn.Class =>
        val inner = scope ++ c.ctor.paramClauses.flatMap(_.values).map(constructorEntry(c, _))
        c.children.flatMap(visit(_, inner))
      case block: Term.Block =>
        val inner = scope ++ binders(block.stats, member = false)
        block.stats.flatMap(visit(_, inner))
      case template: Template =>
        val inner = scope ++ binders(template.body.stats, member = true)
        template.children.flatMap(visit(_, inner))
      case c: Case =>
        val inner = scope ++ c.pat.collect { case Pat.Var(name) => name.value -> false }
        c.children.flatMap(visit(_, inner))
      case f: Term.ForYield =>
        forShape(f, f.enumsBlock.enums, f.body, scope) ++ f.children.flatMap(visit(_, scopeOf(f.enumsBlock.enums, scope)))
      case f: Term.For =>
        forShape(f, f.enumsBlock.enums, f.body, scope) ++ f.children.flatMap(visit(_, scopeOf(f.enumsBlock.enums, scope)))
      case other => other.children.flatMap(visit(_, scope))
    }

    private def opaque(tpe: Type): Boolean = tpe match {
      case Type.Name(name)           => declarations.opaqueTypes(name)
      case Type.Select(_, Type.Name(name)) => declarations.opaqueTypes(name)
      case _                         => false
    }

    private def scopeOf(enums: List[Enumerator], scope: Scope): Scope =
      scope ++ enums.flatMap {
        case Enumerator.Generator(pat, _) => pat.collect { case Pat.Var(name) => name.value -> false }
        case Enumerator.Val(pat, _)       => pat.collect { case Pat.Var(name) => name.value -> false }
        case _                            => Nil
      }

    private def parameterEntry(p: Term.Param): (String, Boolean) =
      p.name.value -> p.decltpe.exists(isFunctionType(_, declarations.functionAliases))

    /** A constructor parameter is a function value only while it is a plain parameter: a `val`, or a case class's, is a
     *  member, and a member works. */
    private def constructorEntry(c: Defn.Class, p: Term.Param): (String, Boolean) = {
      val member = c.mods.exists(_.is[Mod.Case]) || p.mods.exists(m => m.is[Mod.ValParam] || m.is[Mod.VarParam])
      p.name.value -> (!member && parameterEntry(p)._2)
    }

    /** What a block's (local) or template's (member) statements bind: a local `val` / `var` is a function value when its
     *  declared type or its right-hand side says so; a member, a `def` or an object is not (a member works). */
    private def binders(stats: List[Stat], member: Boolean): Seq[(String, Boolean)] = stats.flatMap {
      case v: Defn.Val    => valueEntries(v.pats, v.decltpe, v.rhs, member)
      case v: Defn.Var    => valueEntries(v.pats, v.decltpe, v.body, member)
      case d: Defn.Def    => Seq(d.name.value -> false)
      case o: Defn.Object => Seq(o.name.value -> false)
      case _              => Nil
    }

    private def valueEntries(patterns: List[Pat], declared: Option[Type], right: Term, member: Boolean): Seq[(String, Boolean)] = {
      val function = !member && (declared.exists(isFunctionType(_, declarations.functionAliases)) || isLambda(right))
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

    /** A `for` is `map` / `foreach` of a lambda over its last generator, when only guards follow that generator. */
    private def forShape(whole: Tree, enums: List[Enumerator], body: Term, scope: Scope): Seq[Safety.Finding] = {
      val lastGenerator = enums.lastIndexWhere(_.is[Enumerator.Generator])
      val rest = if (lastGenerator < 0) Nil else enums.drop(lastGenerator + 1)
      enums.lift(lastGenerator) match {
        case Some(Enumerator.Generator(Pat.Var(name), _)) if rest.forall(_.is[Enumerator.Guard]) =>
          shapeOf(whole, List(name.value), body, scope ++ scopeOf(enums, scope))
        case _ => Nil
      }
    }

    /** A finding when `body` is one call of a function value with each of `parameters` unwrapped, in order. */
    private def shapeOf(lambda: Tree, parameters: List[String], body: Tree, scope: Scope): Seq[Safety.Finding] =
      soleStatement(body) match {
        case call: Term.Apply if parameters.nonEmpty && isFunctionValue(call.fun, scope) && unwraps(parameters, call) =>
          Seq(Safety.Finding(lambda.pos.startLine + 1, lambda.text.linesIterator.nextOption().getOrElse("").trim))
        case _ => Nil
      }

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
