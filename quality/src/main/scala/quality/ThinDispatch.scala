package quality

import scala.meta.*

/**
 * THE DISPATCH HEADS of the Scala `mixed` measure (CLAUDE.md, "Side effects live at the leaves", item 6: a branch that only
 * DISPATCHES on a pure decision's result is not counted; the owner, 2026-12-04). A HEAD is a `match` or an `if`
 *  - on a DECIDED value: a call (`Refresh.decide(movie, fetched, now)`) -- its receiver a plain path, never another call --,
 *    a val bound to one, a member of one (`outcome.changed`) or its negation; or, for a `match` only, a parameter whose
 *    cases take the user's own types apart (the decision was the caller's: `case Changed(rating, at) =>`, never
 *    `Some`, `None`, a literal) -- or a constructor val of the method's class typed by one of the source's data enums
 *    (`pacing match { case Pacing.FixedRate => ... }`: the caller decided it when it built the object);
 *  - with no guard, and a scrutinee and arms holding no decision;
 *  - and which sits in no other decision (a loop, a `try`, another `match` or `if`).
 * A head's branches leave the count (MixedMethods.counted) when it is STRAIGHT (the owner, 2026-12-04; one rule, the 2026-12-01
 * "whole thin dispatch" retired the same day): its scrutinee is a value (no lambda, no block: `Try { ... }`,
 * `found.fold(..)(write => repo.replace(write))` run an effect) and every ARM is STRAIGHT -- plain values, calls over values
 * (`repo.update(id, Rating.of(rating), at)`) and vals naming one, one after another; a lambda or an operator (`at + 1`) is
 * COMPUTATION, a fat arm (an interpolation only formats a log line) -- unless its decided call is itself an effect, an arm
 * holds two effects (a log line is none) or IO following an earlier head precedes it (IO interleaved between decisions).
 * An ATOMIC SWAP (`state.modify(_.admit(id, now))`, `updateAndGet`, `getAndUpdate` on a plain path) is a decided value when its one
 * function is a single call over values (a lambda that is only that call): the swap's lambda is the call's carrier, not computation, and
 * the decided call is the function's own (`admit`), so a function that performs an effect still counts (MixedMethods.counted checks its
 * name against the effect sites on the head's lines). A function with an operator, a block, a guard or two calls is no swap here: it counts.
 */
object ThinDispatch {

  /** One head: the name of the call its scrutinee is (none for a parameter), the source lines (1-based) holding that
   *  call, each arm's lines, the branches it adds to the `mixed` count (MethodMeasures' cyclomatic count, a two-arm match's
   *  else left out as MixedMethods.counted leaves it), and whether it is
   *  STRAIGHT (its scrutinee and every arm values and calls over values, above): only a straight head's branches leave the count. */
  final case class Head(call: Option[String], from: Int, to: Int, arms: Seq[(Int, Int)], branches: Int, straight: Boolean)

  /** The user's own types a `match` on a parameter takes apart is none of these. */
  private val Library = Set("Some", "None", "Left", "Right", "Nil", "Success", "Failure", "true", "false", "Try", "Option", "Either")

  /** The dispatch heads of a method's body, in source order: a `match` or `if` on a decided value, no guard, its scrutinee and
   *  arms holding no decision; straight or not. */
  def of(parameters: Set[String], body: Tree, enumFields: Set[String] = Set.empty): Seq[Head] = {
    val vals = bound(body)
    // a local val of the field's name hides it
    val taken = parameters ++ (enumFields -- vals.keySet)
    def lines(t: Tree): (Int, Int) = (t.pos.startLine + 1, t.pos.endLine + 1)
    def head(t: Tree): Option[Head] = t match {
      case m: Term.Match =>
        val cases = m.casesBlock.cases
        val decision = decided(m.expr, vals, 0).map { case (name, at) => (Option(name), at) }
          .orElse(Option.when(ownTypes(m, taken))((None, m.expr)))
        decision.filter(_ => !has(m.expr) && cases.forall(c => c.cond.isEmpty && !has(c.body))).map { case (name, at) =>
          val default = cases.lastOption.exists(_.pat.isInstanceOf[Pat.Wildcard])
          Head(name, lines(at)._1, lines(at)._2, cases.map(c => lines(c.body)), cases.size - (if (default) 1 else 0) - (if (MixedDecisions.twoArms(cases)) 1 else 0),
            value(at) && cases.forall(c => straight(c.body)))
        }
      case i: Term.If =>
        decided(i.cond, vals, 0).filter(_ => !has(i.cond) && !has(i.thenp) && !has(i.elsep)).map { case (name, at) =>
          Head(Some(name), lines(at)._1, lines(at)._2, Seq(lines(i.thenp), lines(i.elsep)), 1,
            value(at) && straight(i.thenp) && straight(i.elsep))
        }
      case _ => None
    }
    def walk(t: Tree): Seq[Head] = head(t) match {
      case Some(h) => Seq(h)
      case None if branching(t) => Nil
      case None => t.children.flatMap(walk)
    }
    walk(body)
  }

  /** Whether an arm holds no computation: values, calls over values and vals naming one, one after another (a log line
   *  beside the one effect: the measure counts the arm's effects). */
  private def straight(t: Tree): Boolean = t match {
    case b: Term.Block => b.stats.forall {
      case v: Defn.Val => v.pats.forall(_.isInstanceOf[Pat.Var]) && value(v.rhs)
      case stat => value(stat)
    }
    case _ => value(t)
  }

  private def value(t: Tree): Boolean = t match {
    case _: Lit | _: Term.Name | _: Term.This | _: Term.Placeholder => true
    case s: Term.Select => value(s.qual)
    case a: Term.Apply => swapped(a) match {
      case Some((_, call)) => value(call)
      case None            => value(a.fun) && a.argClause.values.forall(value)
    }
    case a: Term.ApplyType => value(a.fun)
    case a: Term.Ascribe => value(a.expr)
    case n: Term.New => n.init.argClauses.flatMap(_.values).forall(value)
    case a: Term.Assign => value(a.rhs)
    case t: Term.Tuple => t.args.forall(value)
    case i: Term.Interpolate => i.args.forall(a => !has(a) && !hasLambda(a)) // a log line's formatting decides nothing
    case t: Term.Throw => value(t.expr)
    case r: Term.Return => value(r.expr)
    case _ => false
  }

  /** The single-name vals of a body, by name: what a scrutinee named by one is read through. */
  private def bound(t: Tree): Map[String, Term] = {
    val own = t match {
      case v: Defn.Val => v.pats match {
        case Seq(p: Pat.Var) => Map(p.name.value -> v.rhs)
        case _ => Map.empty[String, Term]
      }
      case _ => Map.empty[String, Term]
    }
    t.children.map(bound).foldLeft(own)(_ ++ _)
  }

  private def stable(q: Term): Boolean = q match {
    case _: Term.Name | _: Term.This => true
    case s: Term.Select => stable(s.qual)
    case _ => false
  }

  private def callee(fun: Term): Option[String] = fun match {
    case n: Term.Name => Some(n.value)
    case s: Term.Select if stable(s.qual) => Some(s.name.value)
    case a: Term.Apply => callee(a.fun)
    case a: Term.ApplyType => callee(a.fun)
    case _ => None
  }

  private val Swaps = Set("modify", "updateAndGet", "getAndUpdate")

  /** An atomic swap on a plain path whose one argument is a lambda that is only a call (`_.admit(id)`, `s => s.admit(id)`): the
   *  call's own name and the call. Anything else (a block, an operator, a second call in the lambda) is no swap. */
  private def swapped(a: Term.Apply): Option[(String, Term.Apply)] = {
    def carried(fun: Term): Boolean = fun match {
      case s: Term.Select => s.qual.isInstanceOf[Term.Placeholder] || stable(s.qual)
      case _ => false
    }
    val function = a.fun match {
      case s: Term.Select if Swaps(s.name.value) && stable(s.qual) => a.argClause.values.headOption.filter(_ => a.argClause.values.size == 1)
      case _ => None
    }
    function.collect { case Term.AnonymousFunction(call: Term.Apply) => call; case Term.Function.After_4_6_0(Term.ParamClause(Seq(_), _), call: Term.Apply) => call }
      .filter(call => carried(call.fun)).flatMap(call => call.fun match { case s: Term.Select => Some(s.name.value -> call); case _ => None })
  }

  /** A decided value's call name and the tree whose lines hold the call (a bound val's right-hand side). */
  private def decided(t: Term, vals: Map[String, Term], depth: Int): Option[(String, Tree)] =
    if (depth > 6) None
    else t match {
      case a: Term.Apply => swapped(a).map(_._1 -> a).orElse(callee(a.fun).map(_ -> a))
      case s: Term.Select => decided(s.qual, vals, depth + 1)
      case u: Term.ApplyUnary => decided(u.arg, vals, depth + 1)
      case n: Term.Name => vals.get(n.value).flatMap(decided(_, vals, depth + 1))
      case _ => None
    }

  private def ownTypes(m: Term.Match, parameters: Set[String]): Boolean = m.expr match {
    case n: Term.Name if parameters(n.value) => m.casesBlock.cases.forall(c => c.cond.isEmpty && own(c.pat))
    case _ => false
  }

  private def own(p: Pat): Boolean = p match {
    case e: Pat.Extract => callee(e.fun).exists(!Library(_)) && e.argClause.values.forall(own)
    case _: Pat.Wildcard | _: Pat.Var | _: Pat.Typed => true
    case n: Term.Name => !Library(n.value)
    case s: Term.Select => !Library(s.name.value)
    case a: Pat.Alternative => own(a.lhs) && own(a.rhs)
    case b: Pat.Bind => own(b.rhs)
    case _ => false
  }

  private def hasLambda(t: Tree): Boolean = t match {
    case _: Term.Function | _: Term.AnonymousFunction => true
    case _ => t.children.exists(hasLambda)
  }

  /** Whether anything decides in `t`. */
  private def has(t: Tree): Boolean = branching(t) || t.children.exists(has)

  /** A node that decides: every construct MethodMeasures counts. */
  private def branching(t: Tree): Boolean = t match {
    case _: Term.Match | _: Term.If | _: Term.PartialFunction | _: Term.Try | _: Term.TryWithHandler | _: Term.While | _: Term.Do |
         _: Term.For | _: Term.ForYield | _: Enumerator.Guard => true
    case op: Term.ApplyInfix => op.op.value == "&&" || op.op.value == "||"
    case _ => false
  }
}
