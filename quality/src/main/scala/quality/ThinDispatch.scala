package quality

import scala.meta.*

/**
 * THE DISPATCH HEADS of the Scala `mixed` measure (CLAUDE.md, "Side effects live at the leaves", item 6: a branch that only
 * DISPATCHES on a pure decision's result is not counted; the owner, 2026-12-04). A HEAD is a `match` or an `if`
 *  - on a DECIDED value: a call (`Refresh.decide(movie, fetched, now)`) -- its receiver a plain path, never another call --,
 *    a val bound to one, a member of one (`outcome.changed`) or its negation; or, for a `match` only, a parameter whose
 *    cases take the user's own types apart (the decision was the caller's: `case Changed(rating, at) =>`, never
 *    `Some`, `None`, a literal);
 *  - with no guard, and a scrutinee and arms holding no decision;
 *  - and which sits in no other decision (a loop, a `try`, another `match` or `if`).
 * Two rules read the heads (MixedMethods.counted), and a method counts the LEAST either leaves:
 *  - THE WHOLE THIN DISPATCH (2026-12-01): a method whose every branching construct is a head, none on an effect's result,
 *    counts nothing;
 *  - THE STRAIGHT HEAD (the owner, 2026-12-04): a head whose scrutinee is a value (no lambda, no block: `Try { ... }`,
 *    `found.fold(..)(write => repo.replace(write))` run an effect) and whose every ARM is STRAIGHT -- plain values, calls
 *    over values (`repo.update(id, Rating.of(rating), at)`) and vals naming one, one after another; a lambda or an operator
 *    (`at + 1`) is COMPUTATION, a fat arm (an interpolation only formats a log line) -- leaves its own branches out of the
 *    count, beside any other decision, unless its decided call is itself an effect, an arm holds two effects (a log line is
 *    none) or IO following an earlier head precedes it (IO interleaved between decisions).
 */
object ThinDispatch {

  /** One head: the name of the call its scrutinee is (none for a parameter), the source lines (1-based) holding that
   *  call, each arm's lines, the branches it adds to the cyclomatic complexity (MethodMeasures' count), and whether it is
   *  STRAIGHT (its scrutinee and every arm values and calls over values, above): only a straight head's branches leave the count. */
  final case class Head(call: Option[String], from: Int, to: Int, arms: Seq[(Int, Int)], branches: Int, straight: Boolean)

  /** A method's heads, in source order, and whether they are all its branching (`whole`: the 2026-12-01 thin dispatch,
   *  whose arms need only hold no decision -- kept as it was, the owner's 2026-12-04 rule only takes counts away). */
  final case class Dispatch(heads: Seq[Head], whole: Boolean) {
    def ++(other: Dispatch): Dispatch = Dispatch(heads ++ other.heads, whole && other.whole)
  }
  object Dispatch { val none: Dispatch = Dispatch(Nil, whole = false) }

  /** The user's own types a `match` on a parameter takes apart is none of these. */
  private val Library = Set("Some", "None", "Left", "Right", "Nil", "Success", "Failure", "true", "false", "Try", "Option", "Either")

  /** The dispatch heads of a method's body: a `match` or `if` on a decided value, no guard, its scrutinee and arms holding no
   *  decision; straight or not. */
  def of(parameters: Set[String], body: Tree): Dispatch = {
    val vals = bound(body)
    def lines(t: Tree): (Int, Int) = (t.pos.startLine + 1, t.pos.endLine + 1)
    def head(t: Tree): Option[Head] = t match {
      case m: Term.Match =>
        val cases = m.casesBlock.cases
        val decision = decided(m.expr, vals, 0).map { case (name, at) => (Option(name), at) }
          .orElse(Option.when(ownTypes(m, parameters))((None, m.expr)))
        decision.filter(_ => !has(m.expr) && cases.forall(c => c.cond.isEmpty && !has(c.body))).map { case (name, at) =>
          val default = cases.lastOption.exists(_.pat.isInstanceOf[Pat.Wildcard])
          Head(name, lines(at)._1, lines(at)._2, cases.map(c => lines(c.body)), cases.size - (if (default) 1 else 0),
            value(at) && cases.forall(c => straight(c.body)))
        }
      case i: Term.If =>
        decided(i.cond, vals, 0).filter(_ => !has(i.cond) && !has(i.thenp) && !has(i.elsep)).map { case (name, at) =>
          Head(Some(name), lines(at)._1, lines(at)._2, Seq(lines(i.thenp), lines(i.elsep)), 1,
            value(at) && straight(i.thenp) && straight(i.elsep))
        }
      case _ => None
    }
    def walk(t: Tree): Dispatch = head(t) match {
      case Some(h) => Dispatch(Seq(h), whole = true)
      case None if branching(t) => Dispatch(Nil, whole = false)
      case None => t.children.map(walk).foldLeft(Dispatch(Nil, whole = true))(_ ++ _)
    }
    val found = walk(body)
    found.copy(whole = found.whole && found.heads.nonEmpty)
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
    case a: Term.Apply => value(a.fun) && a.argClause.values.forall(value)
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

  /** A decided value's call name and the tree whose lines hold the call (a bound val's right-hand side). */
  private def decided(t: Term, vals: Map[String, Term], depth: Int): Option[(String, Tree)] =
    if (depth > 6) None
    else t match {
      case a: Term.Apply => callee(a.fun).map(_ -> a)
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
