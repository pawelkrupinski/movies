package ratchets.quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable

/** THE DISPATCH HEADS of the Scala `mixed` measure (ported from the earlier standalone tool
  * 2026-12-17: a branch that only DISPATCHES on a pure decision's result is not counted; the owner,
  * 2026-12-04). A HEAD is a `match` or an `if`
  *   - on a DECIDED value: a call (`Refresh.decide(movie, fetched, now)`) -- its receiver a plain path, never another
  *     call --, a val bound to one, a member of one (`outcome.changed`) or its negation; or, for a `match` only, a
  *     parameter, or a plain member of one (`pass.trigger`), whose cases take the user's own types apart (the decision
  *     was the caller's: `case Changed(rating, at) =>`, `case RebalanceTrigger.Manual =>`, never `Some`, `None`, a
  *     literal), where a `Left(..)` or `Right(..)` wrapping them is allowed when some case names a type of the user's
  *     (`case Right(TurnClaim.Taken(turn)) =>`; a bare `Left(error)` / `Right(value)` pair is an Either's own
  *     decision); or a constructor val of the method's class typed by one of the source's data enums
  *     (`pacing match { case Pacing.FixedRate => ... }`: the caller decided it when it built the object);
  *   - with no guard, and a scrutinee and arms holding no decision;
  *   - and which sits in no other decision (a loop, a `try`, another `match` or `if`).
  * A head's branches leave the count (MixedMethods.counted) when it is STRAIGHT (the owner, 2026-12-04; one rule, the
  * 2026-12-01 "whole thin dispatch" retired the same day): its scrutinee is a value (no lambda, no block:
  * `Try { ... }`, `found.fold(..)(write => repo.replace(write))` run an effect) and every ARM is STRAIGHT -- plain
  * values, calls over values (`repo.update(id, Rating.of(rating), at)`) and vals naming one, one after another; a
  * lambda or an operator (`at + 1`) is COMPUTATION, a fat arm (an interpolation only formats a log line) -- unless its
  * decided call is itself an effect, an arm holds two effects (a log line is none) or IO following an earlier head
  * precedes it (IO interleaved between decisions). An ATOMIC SWAP (`state.modify(_.admit(id, now))`, `updateAndGet`,
  * `getAndUpdate` on a plain path) is a decided value when its one function is a single call over values (a lambda that
  * is only that call): the swap's lambda is the call's carrier, not computation, and the decided call is the function's
  * own (`admit`), so a function that performs an effect still counts (MixedMethods.counted checks its name against the
  * effect sites on the head's lines). A function with an operator, a block, a guard or two calls is no swap here: it
  * counts.
  */
object ThinDispatch {

  /** One head: the name of the call its scrutinee is (none for a parameter), the source lines (1-based) holding that
    * call, each arm's lines, the branches it adds to the `mixed` count (MethodMeasures' cyclomatic count, a two-arm
    * match's else left out as MixedMethods.counted leaves it), and whether it is STRAIGHT (its scrutinee and every arm
    * values and calls over values, above): only a straight head's branches leave the count.
    */
  final case class Head(
      call: Option[String],
      from: Int,
      to: Int,
      arms: Seq[(Int, Int)],
      branches: Int,
      straight: Boolean)

  /** The user's own types a `match` on a parameter takes apart is none of these. */
  private val Library =
    Set("Some", "None", "Left", "Right", "Nil", "Success", "Failure", "true", "false", "Try", "Option", "Either")

  /** Whether a pattern's name is the library's: one of `Library`, bare or qualified by the standard library's own path
    * (`scala.util.Success`, `util.Failure`, `_root_.scala.Some`). The measure reads source text, with no symbols, so
    * the qualifier is what tells them apart: the same name under the user's own object (an actor's `Status.Success`,
    * `Status.Failure`) is the user's type (v0.41.1). A name imported from such an object and written bare still reads
    * as the library's.
    */
  private def library(t: Term): Boolean = callee(t).exists(Library) && standardQualified(t)

  /** Whether a callee's qualifier is the standard library's path, or it has none (a bare name). */
  private def standardQualified(t: Term): Boolean = t match {
    case s: Term.Select    => standardPath(s.qual)
    case a: Term.ApplyType => standardQualified(a.fun)
    case _                 => true
  }

  private def standardPath(t: Term): Boolean = t match {
    case n: Term.Name   => n.value == "scala" || n.value == "_root_" || n.value == "util"
    case s: Term.Select => standardPath(s.qual)
    case _              => false
  }

  /** The dispatch heads of a method's body, in source order: a `match` or `if` on a decided value, no guard, its
    * scrutinee and arms holding no decision; straight or not.
    */
  def of(parameters: Set[String], body: Tree, enumFields: Set[String] = Set.empty): Seq[Head] = {
    val vals = bound(body)
    // a local val of the field's name hides it
    walkHeads(body, vals, parameters ++ (enumFields -- vals.keySet))
  }

  private def walkHeads(t: Tree, vals: Map[String, Term], taken: Set[String]): Seq[Head] =
    headOf(t, vals, taken) match {
      case Some(h)              => Seq(h)
      case None if branching(t) => Nil
      case None                 => t.children.flatMap(walkHeads(_, vals, taken))
    }

  private def headOf(t: Tree, vals: Map[String, Term], taken: Set[String]): Option[Head] = t match {
    case m: Term.Match => matchHead(m, vals, taken)
    case i: Term.If    => ifHead(i, vals)
    case _             => None
  }

  private def lines(t: Tree): (Int, Int) = (t.pos.startLine + 1, t.pos.endLine + 1)

  private def matchHead(m: Term.Match, vals: Map[String, Term], taken: Set[String]): Option[Head] = {
    val cases = m.casesBlock.cases
    val decision = decided(m.expr, vals, 0)
      .map { case (name, at) => (Option(name), at) }
      .orElse(ownTypes(m, taken).map(member => (member, m.expr)))
    decision.filter(_ => !has(m.expr) && cases.forall(c => c.cond.isEmpty && !has(c.body))).map { case (name, at) =>
      Head(
        name,
        lines(at)._1,
        lines(at)._2,
        cases.map(c => lines(c.body)),
        branchesOf(cases),
        value(at) && cases.forall(c => straight(c.body))
      )
    }
  }

  /** The branches a match takes: its cases, less a wildcard default and less one of two arms (an if / else). */
  private def branchesOf(cases: List[Case]): Int =
    cases.size - (if (cases.lastOption.exists(_.pat.is[Pat.Wildcard])) 1 else 0) -
      (if (MixedDecisions.twoArms(cases)) 1 else 0)

  private def ifHead(i: Term.If, vals: Map[String, Term]): Option[Head] =
    decided(i.cond, vals, 0).filter(_ => !has(i.cond) && !has(i.thenp) && !has(i.elsep)).map { case (name, at) =>
      Head(
        Some(name),
        lines(at)._1,
        lines(at)._2,
        Seq(lines(i.thenp), lines(i.elsep)),
        1,
        value(at) && straight(i.thenp) && straight(i.elsep))
    }

  /** The boolean-operator chains that only COMBINE VALUES: the whole body of a lambda or of a `for ... yield`, every
    * operand a value (a name, a member, a call over values, a lambda that only selects a member) or its negation
    * (`issued || inPool || orders.nonEmpty`, `turn => limits.isRebalancedBy(hotWallet)(turn) && isArrival(turn.id)`).
    * One head a chain, its branches the operators it holds and its call the first one. It leaves the count only when no
    * effect site sits on its lines (MixedMethods.dispatching): the chain then computes over values read before it, an
    * operand that did IO would be a decision interleaved with it. An operator in an `if`'s condition, a `match` or an
    * arm is no such chain: it steers the control flow around the IO.
    */
  def operators(body: Tree): Seq[Head] = {
    def walk(t: Tree): Seq[Head] =
      (t match {
        case f: Term.Function          => chain(f.body)
        case f: Term.AnonymousFunction => chain(f.body)
        case f: Term.ForYield          => chain(f.body)
        case _                         => None
      }).fold(t.children.flatMap(walk))(Seq(_))
    walk(body)
  }

  private def logical(op: Term.ApplyInfix): Boolean =
    MethodMeasures.LogicalOperators(op.op.value) && op.argClause.values.size == 1

  private def flatten(t: Term): (Seq[String], Seq[Term]) = t match {
    case op: Term.ApplyInfix if logical(op) =>
      val (leftOps, leftOperands) = flatten(op.lhs)
      val rights = op.argClause.values.map(flatten) // exactly one operand: `logical` holds
      ((leftOps :+ op.op.value) ++ rights.flatMap(_._1), leftOperands ++ rights.flatMap(_._2))
    case operand => (Nil, Seq(operand))
  }

  private def operand(t: Term): Boolean = t match {
    case u: Term.ApplyUnary => u.op.value == "!" && operand(u.arg)
    case other              => value(other)
  }

  private def chain(t: Term): Option[Head] = t match {
    case op: Term.ApplyInfix if logical(op) =>
      val (operators, operands) = flatten(op)
      Option.when(operands.forall(operand))(
        Head(operators.headOption, t.pos.startLine + 1, t.pos.endLine + 1, Nil, operators.size, straight = true))
    case _ => None
  }

  /** Whether an arm holds no computation: values, calls over values and vals naming one, one after another (a log line
    * beside the one effect: the measure counts the arm's effects).
    */
  private def straight(t: Tree): Boolean = t match {
    case b: Term.Block =>
      b.stats.forall {
        case v: Defn.Val => v.pats.forall(_.is[Pat.Var]) && value(v.rhs)
        case stat        => value(stat)
      }
    case _ => value(t)
  }

  private def value(t: Tree): Boolean = t match {
    case _: Lit | _: Term.Name | _: Term.This | _: Term.Placeholder => true
    case s: Term.Select                                             => value(s.qual)
    case a: Term.Apply                                              =>
      swapped(a) match {
        case Some((_, call)) => value(call)
        case None            => value(a.fun) && a.argClause.values.forall(value)
      }
    case a: Term.ApplyType                                => value(a.fun)
    case f: (Term.Function | Term.AnonymousFunction)      => projection(f)
    case other                                            => valueOfParts(other)
  }

  /** Whether a construct that holds other terms (an ascription, a `new`, an assignment, a tuple, a log line's interpolation, a
    * throw or a return) is a value: every term it holds is.
    */
  private def valueOfParts(t: Tree): Boolean = t match {
    case a: Term.Ascribe     => value(a.expr)
    case n: Term.New         => n.init.argClauses.flatMap(_.values).forall(value)
    case a: Term.Assign      => value(a.rhs)
    case t: Term.Tuple       => t.args.forall(value)
    case i: Term.Interpolate => i.args.forall(a => !has(a) && !hasLambda(a)) // a log line's formatting decides nothing
    case t: Term.Throw       => value(t.expr)
    case r: Term.Return      => value(r.expr)
    case _                   => false
  }

  /** A lambda that only selects a member (`_.network`, `wallet => wallet.address`): a projection, no computation. */
  private def projection(f: Term): Boolean = {
    def member(t: Term, root: Option[String]): Boolean = t match {
      case s: Term.Select      => member(s.qual, root)
      case _: Term.Placeholder => root.isEmpty
      case n: Term.Name        => root.contains(n.value)
      case _                   => false
    }
    f match {
      case Term.AnonymousFunction(body: Term.Select)                                         => member(body, None)
      case Term.Function.After_4_6_0(Term.ParamClause(Seq(parameter), _), body: Term.Select) =>
        member(body, Some(parameter.name.value))
      case _ => false
    }
  }

  /** The single-name vals of a body, by name: what a scrutinee named by one is read through. */
  private def bound(t: Tree): Map[String, Term] = {
    val own = t match {
      case v: Defn.Val =>
        v.pats match {
          case Seq(p: Pat.Var) => Map(p.name.value -> v.rhs)
          case _               => Map.empty[String, Term]
        }
      case _ => Map.empty[String, Term]
    }
    t.children.map(bound).foldLeft(own)(_ ++ _)
  }

  private def stable(q: Term): Boolean = q match {
    case _: Term.Name | _: Term.This => true
    case s: Term.Select              => stable(s.qual)
    case _                           => false
  }

  private def callee(fun: Term): Option[String] = fun match {
    case n: Term.Name                     => Some(n.value)
    case s: Term.Select if stable(s.qual) => Some(s.name.value)
    case a: Term.Apply                    => callee(a.fun)
    case a: Term.ApplyType                => callee(a.fun)
    case _                                => None
  }

  private val Swaps = Set("modify", "updateAndGet", "getAndUpdate")

  /** An atomic swap on a plain path whose one argument is a lambda that is only a call (`_.admit(id)`,
    * `s => s.admit(id)`): the call's own name and the call. Anything else (a block, an operator, a second call in the
    * lambda) is no swap.
    */
  private def swapped(a: Term.Apply): Option[(String, Term.Apply)] = {
    def carried(s: Term.Select): Boolean = s.qual.is[Term.Placeholder] || stable(s.qual)
    val function = a.fun match {
      case s: Term.Select if Swaps(s.name.value) && stable(s.qual) =>
        a.argClause.values.headOption.filter(_ => a.argClause.values.size == 1)
      case _ => None
    }
    function
      .collect {
        case Term.AnonymousFunction(call: Term.Apply)                                 => call;
        case Term.Function.After_4_6_0(Term.ParamClause(Seq(_), _), call: Term.Apply) => call
      }
      .flatMap(call => call.fun match { case s: Term.Select if carried(s) => Some(s.name.value -> call); case _ => None })
  }

  /** A decided value's call name and the tree whose lines hold the call (a bound val's right-hand side). */
  private def decided(t: Term, vals: Map[String, Term], depth: Int): Option[(String, Tree)] =
    if (depth > 6) None
    else
      t match {
        case a: Term.Apply      => swapped(a).map(_._1 -> a).orElse(callee(a.fun).map(_ -> a))
        case s: Term.Select     => decided(s.qual, vals, depth + 1)
        case u: Term.ApplyUnary => decided(u.arg, vals, depth + 1)
        case n: Term.Name       => vals.get(n.value).flatMap(decided(_, vals, depth + 1))
        case _                  => None
      }

  /** A `match` on a parameter, or on a plain member of one, whose cases take the user's own types apart: the member's
    * name (a member is a call as far as the effect sites go: MixedMethods.dispatching asks whether it performs IO),
    * none for the parameter itself; absent when it is not such a match.
    */
  private def ownTypes(m: Term.Match, parameters: Set[String]): Option[Option[String]] = {
    val cases = m.casesBlock.cases
    val member: Option[Option[String]] = m.expr match {
      case n: Term.Name if parameters(n.value)       => Some(None)
      case s: Term.Select if memberOf(s, parameters) => Some(Some(s.name.value))
      case _                                         => None
    }
    member.filter(_ =>
      cases.forall(c => c.cond.isEmpty && own(c.pat)) && (!cases.exists(c => wrapped(c.pat)) || cases.exists(c =>
        userType(c.pat))))
  }

  /** A path of plain names (`pass.trigger`) rooted at a parameter. */
  private def memberOf(s: Term.Select, parameters: Set[String]): Boolean = s.qual match {
    case n: Term.Name   => parameters(n.value)
    case q: Term.Select => memberOf(q, parameters)
    case _              => false
  }

  /** The either's own arms: `Left(..)` and `Right(..)` wrap a pattern without being a decision of the user's. */
  private val Wrappers = Set("Left", "Right")

  private def wrapper(e: Pat.Extract): Boolean = e.argClause.values.size == 1 && callee(e.fun).exists(Wrappers)

  private def wrapped(p: Pat): Boolean = p match {
    case e: Pat.Extract => wrapper(e)
    case _              => false
  }

  /** Whether a pattern names a type of the user's: an extractor or a stable id that is not the library's. */
  private def userType(p: Pat): Boolean = p match {
    case e: Pat.Extract => if (wrapper(e)) e.argClause.values.exists(userType) else named(e.fun)
    case n: Term.Name   => !library(n)
    case s: Term.Select => !library(s)
    case a: Pat.Alternative => userType(a.lhs) || userType(a.rhs)
    case b: Pat.Bind        => userType(b.rhs)
    case _                  => false
  }

  /** An extractor naming a type of the user's: a plain path (`Changed`, `Status.Success`) that is not the library's. */
  private def named(fun: Term): Boolean = callee(fun).isDefined && !library(fun)

  private def own(p: Pat): Boolean = p match {
    case e: Pat.Extract => e.argClause.values.forall(own) && (wrapper(e) || named(e.fun))
    case _: Pat.Wildcard | _: Pat.Var | _: Pat.Typed => true
    case n: Term.Name                                => !library(n)
    case s: Term.Select                              => !library(s)
    case a: Pat.Alternative                          => own(a.lhs) && own(a.rhs)
    case b: Pat.Bind                                 => own(b.rhs)
    case _                                           => false
  }

  private def hasLambda(t: Tree): Boolean = t match {
    case _: Term.Function | _: Term.AnonymousFunction => true
    case _                                            => t.children.exists(hasLambda)
  }

  /** Whether anything decides in `t`. */
  private def has(t: Tree): Boolean = branching(t) || t.children.exists(has)

  /** A node that decides: every construct MethodMeasures counts. */
  private def branching(t: Tree): Boolean = t match {
    case _: Term.Match | _: Term.If | _: Term.PartialFunction | _: Term.Try | _: Term.TryWithHandler | _: Term.While |
        _: Term.Do | _: Term.For | _: Term.ForYield | _: Enumerator.Guard =>
      true
    case op: Term.ApplyInfix => MethodMeasures.LogicalOperators(op.op.value)
    case _                   => false
  }
}
