package ratchets.quality

import scala.meta.*
import scala.meta.transversers.XtensionCollectionLikeUI

/** WHERE THE POINT MARKER MAY STAND (Paweł, 2026-12-15). `thePoint { ... }`
  * (org.example.testkit.ThePoint) marks the assertions a test exists to make, and the family measure
  * ([[FamilyTypes.pointBlocks]]) skips them, so it is held to the shape that makes it mean that:
  *
  *   - ONE POINT A TEST: at most one marker per test case (a nested marker is a second one);
  *   - THE POINT CLOSES THE TEST: the marker is the test case's last statement, or the last statement of the wrapper
  *     that statement is (a block, `eventually { ... }`, `withFixture { f => ... }`, `for ... yield`, `new F { ... }`);
  *     a marker outside every test case marks no test's point.
  *
  * A third rule, that a marked block copied from another test's marked block still counts, is the measure's
  * ([[Families]]' `repeatedPoints`), not a refusal here.
  *
  * A TEST CASE is the body ScalaTest registers: `"..." in { ... }` (`is`, `ignore` alike; WordSpec, FlatSpec's `it
  * should "..." in`) and `test("...") { ... }` / `it("...") { ... }`, the innermost one around the marker. Read from
  * every test source naming the marker; a hard limit of 0 (the `point-marker` row, the point-markers ratchet).
  */
object PointMarkers {

  /** A rule a marker breaks, and what it says to whoever broke it. */
  enum Rule(val says: String) derives CanEqual {
    case OnePerTest
        extends Rule(
          "a second `thePoint { }` in one test case: a test makes ONE point; keep the main assertions in one marker and" +
            " move the secondary checks out of it (a domain helper the tests share)")
    case LastStatement
        extends Rule(
          "`thePoint { }` is not the test case's last statement: the point closes the test; move the steps after it" +
            " above it, and never mark assertions outside a test case (a helper's are secondary checks)")
  }

  /** A marker breaking a rule: its source and line. */
  final case class Finding(path: String, line: Int, rule: Rule)

  /** The infix words registering a test case (`"..." in { ... }`). */
  private val InfixTestWords = Set("in", "is", "ignore")

  /** The calls registering a test case (`test("...") { ... }`). */
  private val CalledTestWords = Set("test", "it", "ignore", "scenario", "property")

  /** The findings of the test sources (path -> text) naming the marker, or the sources scalameta cannot read. */
  def of(sources: Seq[(String, String)]): Either[Seq[String], Seq[Finding]] = {
    val read =
      sources.filter(_._2.contains(FamilyTypes.PointMarker)).map((path, text) => path -> MethodMeasures.parse(path, text))
    val unread = read.collect { case (_, Left(error)) => error }
    if (unread.nonEmpty) Left(unread)
    else Right(read.collect { case (path, Right(tree)) => findingsIn(path, tree) }.flatten)
  }

  /** The markers of one parsed source breaking a rule, in line order. */
  def findingsIn(path: String, tree: Tree): Seq[Finding] = {
    val markers = tree.collect { case call: Term.Apply if FamilyTypes.isPointMarker(call) => call }
    val bodies = tree.collect(Function.unlift(testBody))
    val owned = markers.map(marker =>
      marker -> bodies.filter(encloses(_, marker)).minByOption(body => body.pos.end - body.pos.start))
    val misplaced = owned.collect {
      case (marker, None)                                           => marker
      case (marker, Some(body)) if !tails(body).exists(_ eq marker) => marker
    }
    val repeated = owned
      .collect { case (marker, Some(body)) => body -> marker }
      .groupMap(_._1)(_._2)
      .values
      .flatMap(_.sortBy(_.pos.start).drop(1))
    (misplaced.map(at(path, _, Rule.LastStatement)) ++ repeated.map(at(path, _, Rule.OnePerTest)))
      .sortBy(f => (f.line, f.rule.ordinal))
  }

  private def at(path: String, marker: Tree, rule: Rule): Finding = Finding(path, marker.pos.startLine + 1, rule)

  /** The body a test case registers, when `t` registers one. */
  private def testBody(t: Tree): Option[Term] = t match {
    case infix: Term.ApplyInfix if InfixTestWords(infix.op.value) => infix.argClause.values.lastOption
    case call: Term.Apply                                         =>
      call.fun match {
        case named: Term.Apply if calledWord(named.fun).exists(CalledTestWords) => call.argClause.values.lastOption
        case _: Term                                                            => None
      }
    case _: Tree => None
  }

  private def calledWord(fun: Term): Option[String] = fun match {
    case name: Term.Name => Some(name.value)
    case _: Term         => None
  }

  private def encloses(outer: Tree, inner: Tree): Boolean =
    outer.pos.start <= inner.pos.start && inner.pos.end <= outer.pos.end

  /** A test body's TAIL: itself and, within it, the last statement of each block or wrapper it ends in. */
  private def tails(t: Tree): List[Tree] = t :: (t match {
    case block: Term.Block            => block.stats.lastOption.toList.flatMap(tails)
    case call: Term.Apply             => call.argClause.values.lastOption.toList.flatMap(tails)
    case function: Term.Function      => tails(function.body)
    case comprehension: Term.ForYield => tails(comprehension.body)
    case created: Term.NewAnonymous   => created.templ.body.stats.lastOption.toList.flatMap(tails)
    case _: Tree                      => Nil
  })

  /** The limit row, then a row per source breaking a rule: how many of its markers do. */
  def rows(findings: Seq[Finding]): Seq[String] =
    "limit\tpoint-marker\t0" +: findings
      .groupBy(_.path)
      .toSeq
      .sortBy(_._1)
      .map((path, found) => s"point-marker\t$path\t${found.size}")

  /** One line a finding for bin/ratchet-explain: `point-marker<TAB><path><TAB>finding<TAB><path>:<line><TAB><rule>`. */
  def explained(findings: Seq[Finding]): Seq[String] =
    findings.map(f => s"point-marker\t${f.path}\tfinding\t${f.path}:${f.line}\t${f.rule.says}")
}
