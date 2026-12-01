package quality

import scala.meta.*

/**
 * THE THIN DISPATCH of the Scala `mixed` measure (CLAUDE.md, "Side effects live at the leaves", rule 3: an orchestrator
 * reads, decides in a pure function and dispatches on the decision). A method is a THIN DISPATCH when every branching
 * construct it holds is a HEAD, and a head is a `match` or an `if`
 *  - on a DECIDED value: a call (`Refresh.decide(movie, fetched, now)`) -- its receiver a plain path, never another call --,
 *    a val bound to one, a member of one (`outcome.changed`) or its negation; or, for a `match` only, a parameter whose
 *    cases take the user's own types apart (the decision was the caller's: `case Changed(rating, at) =>`, never
 *    `Some`, `None`, a literal or a guard);
 *  - whose scrutinee holds no branch of its own and whose branches (every case, both arms) hold none either: only
 *    calls and values -- a further decision in a branch, a guard, an `else if`, `&&`, a loop, a `for`, a `catch` is a real
 *    decision, and the method stays `mixed`;
 *  - and which sits in no other head's branch.
 * A call whose effect decides -- `repo.find(id) match`, `repo.find(id).isDefined` (a call on a call) -- is no decided value; and
 * a call is told from an effect by the effect sites on its lines (MixedMethods: a head's call name among the sites'
 * called names is an effect).
 */
object ThinDispatch {

  /** One head: the name of the call its scrutinee is (none for a parameter) and the source lines (1-based) holding it. */
  final case class Head(call: Option[String], from: Int, to: Int)

  /** The user's own types a `match` on a parameter takes apart is none of these. */
  private val Library = Set("Some", "None", "Left", "Right", "Nil", "Success", "Failure", "true", "false", "Try", "Option", "Either")

  /** The heads of a method's body when all its branching is thin dispatch (at least one), else none. */
  def of(parameters: Set[String], body: Tree): Option[Seq[Head]] = {
    val vals = bound(body)
    val heads = Seq.newBuilder[Head]
    def clean(t: Tree): Boolean = t match {
      case m: Term.Match => matchHead(m)
      case i: Term.If => ifHead(i)
      case _ if branching(t) => false
      case _ => t.children.forall(clean)
    }
    def free(t: Tree): Boolean = !has(t)
    def matchHead(m: Term.Match): Boolean = {
      val head = decided(m.expr, vals, 0).map(d => Head(Some(d._1), d._2.pos.startLine + 1, d._2.pos.endLine + 1))
        .orElse(Some(Head(None, m.expr.pos.startLine + 1, m.expr.pos.endLine + 1)).filter(_ => ownTypes(m, parameters)))
      val ok = head.nonEmpty && free(m.expr) && m.casesBlock.cases.forall(c => c.cond.isEmpty && free(c.body))
      if (ok) heads += head.get
      ok
    }
    def ifHead(i: Term.If): Boolean = {
      val head = decided(i.cond, vals, 0).map(d => Head(Some(d._1), d._2.pos.startLine + 1, d._2.pos.endLine + 1))
      val ok = head.nonEmpty && free(i.cond) && free(i.thenp) && free(i.elsep)
      if (ok) heads += head.get
      ok
    }
    if (clean(body)) Some(heads.result()).filter(_.nonEmpty) else None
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

  /** Whether anything decides in `t`, a `match` or an `if` included. */
  private def has(t: Tree): Boolean = t match {
    case _: Term.Match | _: Term.If => true
    case _ => branching(t) || t.children.exists(has)
  }

  /** A node that decides: the constructs MethodMeasures counts, but `match` and `if`, which a head may be. */
  private def branching(t: Tree): Boolean = t match {
    case _: Term.PartialFunction | _: Term.Try | _: Term.TryWithHandler | _: Term.While | _: Term.Do | _: Term.For |
         _: Term.ForYield | _: Enumerator.Guard => true
    case op: Term.ApplyInfix => op.op.value == "&&" || op.op.value == "||"
    case _ => false
  }
}
