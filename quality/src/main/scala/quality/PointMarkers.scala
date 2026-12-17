package quality

import scala.meta.*
import scala.meta.transversers.XtensionCollectionLikeUI

/**
 * THE POINT OF A TEST (the owner, 2026-12-17, adopted from a sibling repository: "adopt from bitcashier"). `thePoint { ... }`
 * (testkit's tools.ThePoint, a no-op at run time) wraps the assertion(s) a test case exists to make; the families measure
 * ([[Families]]) reads the ASSERTION statements inside it as no logic and no clone of a test member, so a test member whose
 * point is a canned assertion is told apart from logic. Held to the shape that makes it mean that, over every test source
 * (TestClones.testSources):
 *
 *   point-marker    a marker breaking a rule: a SECOND marker in one test case, or one that is not the test case's LAST
 *                   statement (or the last statement of the wrapper that statement is: a block, `eventually { }`, a call's last
 *                   argument, a lambda's body, `for ... yield`, `new F { }`), or one outside every test case (a helper's checks
 *                   are no test's point). Limit 0, no row ever.
 *   unmarked-tests  a source's test cases holding no marker; frozen at its introduction and only falling, a new source at 0: a
 *                   NEW test needs its marker.
 *
 * A TEST CASE is the body ScalaTest registers: `"..." in { ... }` (`is`, `ignore` alike: FlatSpec's `it should "..." in`,
 * `they should`, WordSpec) and `test("...") { ... }` / `it("...") { ... }` / `scenario` / `property`, the innermost one
 * around a marker.
 */
object PointMarkers {

  /** The marker's name. */
  val Marker = "thePoint"

  /** A rule a marker breaks, and what it says to whoever broke it. */
  enum Rule(val says: String) {
    case OnePerTest extends Rule("a second `thePoint { }` in one test case: a test makes ONE point; move the secondary checks out")
    case LastStatement extends Rule("`thePoint { }` is not the test case's last statement (or stands outside every test case): the point closes the test")
  }

  /** One source's reading: its misplaced markers and its test cases without one. */
  final case class Reading(misplaced: Seq[(Int, Rule)], tests: Int, unmarked: Seq[Int])

  /** The infix words registering a test case (`"..." in { ... }`). */
  private val InfixTestWords = Set("in", "is", "ignore")

  /** The calls registering a test case (`test("...") { ... }`). */
  private val CalledTestWords = Set("test", "it", "ignore", "scenario", "property")

  /** The infix matchers an assertion statement is written with (`x shouldBe y`, `xs should contain(y)`). */
  private val MatcherWords = Set("shouldBe", "should", "shouldEqual", "shouldNot", "shouldNotBe", "shouldMatch", "must", "mustBe", "mustEqual", "mustNot")

  /** The calls an assertion statement is written with (`assert(...)`, `intercept[T](...)`). */
  private val AssertionCalls = Set("assert", "assertResult", "fail", "intercept", "assertThrows")

  /** Whether a call is the marker, `thePoint { ... }`. */
  def isMarker(call: Term.Apply): Boolean = calledName(call.fun).contains(Marker)

  /** One parsed test source read. */
  def of(tree: Tree): Reading = {
    val markers = tree.collect { case call: Term.Apply if isMarker(call) => call }
    val bodies = tree.collect(Function.unlift(testBody))
    val owned = markers.map(marker => marker -> bodies.filter(encloses(_, marker)).minByOption(b => b.pos.end - b.pos.start))
    val misplaced = owned.collect {
      case (marker, None)                                           => marker
      case (marker, Some(body)) if !tails(body).exists(_ eq marker) => marker
    }
    val repeated = owned.collect { case (marker, Some(body)) => body -> marker }.groupMap(_._1)(_._2).values
      .flatMap(_.sortBy(_.pos.start).drop(1))
    val marked = owned.flatMap(_._2).toSet
    // a test case nesting another (a WordSpec `should { ... in }` is no `in`; a test inside a test is rare) counts once a body
    Reading((misplaced.map(line(_) -> Rule.LastStatement) ++ repeated.map(line(_) -> Rule.OnePerTest)).sortBy(f => (f._1, f._2.ordinal)),
      bodies.size, bodies.filterNot(marked).map(line).sorted)
  }

  /** The lines (1-based) of the ASSERTION statements inside each marker of a tree: the point of its test, which the families
   *  measure reads as no logic and no clone of a test member. A setup or action statement inside still counts. */
  def assertionLines(tree: Tree): Set[Int] =
    tree.collect { case marked: Term.Apply if isMarker(marked) => marked.argClause.values.flatMap(statementsOf).filter(isAssertion) }
      .flatten.flatMap(t => (t.pos.startLine + 1) to (t.pos.endLine + 1)).toSet

  /** The rows: the limits, then each source with a misplaced marker and each with an unmarked test case, and how many. */
  def rows(found: Seq[(String, Reading)]): Seq[String] =
    Seq("limit\tpoint-marker\t0", "limit\tunmarked-tests\t0") ++
      found.filter(_._2.misplaced.nonEmpty).sortBy(_._1).map { case (path, r) => s"point-marker\t$path\t${r.misplaced.size}" } ++
      found.filter(_._2.unmarked.nonEmpty).sortBy(_._1).map { case (path, r) => s"unmarked-tests\t$path\t${r.unmarked.size}" }

  /** One line a misplaced marker or unmarked test (scripts/ratchet-explain). */
  def explained(found: Seq[(String, Reading)]): Seq[String] =
    found.sortBy(_._1).flatMap { case (path, r) =>
      r.misplaced.map { case (at, rule) => s"point-marker\t$path\tfinding\t$path:$at\t${rule.says}" } ++
        r.unmarked.map(at => s"unmarked-tests\t$path\tfinding\t$path:$at\ta test case with no `thePoint { }`")
    }

  /** The report's lines: the share of test cases with no marker, the progress figure. */
  def report(found: Seq[(String, Reading)]): Seq[String] = {
    val tests = found.map(_._2.tests).sum
    val unmarked = found.map(_._2.unmarked.size).sum
    val share = if (tests == 0) 0.0 else 100.0 * unmarked / tests
    Seq("", "## Test points", "", f"$unmarked of $tests test cases ($share%.1f%%) carry no `thePoint { }` (held: scala-point-markers-baseline.tsv).")
  }

  private def line(t: Tree): Int = t.pos.startLine + 1

  /** The body a test case registers, when `t` registers one. */
  private def testBody(t: Tree): Option[Term] = t match {
    case infix: Term.ApplyInfix if InfixTestWords(infix.op.value) => infix.argClause.values.lastOption
    case call: Term.Apply => call.fun match {
        case named: Term.Apply if calledName(named.fun).exists(CalledTestWords) => call.argClause.values.lastOption
        case _                                                                  => None
      }
    case _ => None
  }

  private def calledName(fun: Term): Option[String] = fun match {
    case name: Term.Name                          => Some(name.value)
    case Term.Select(_, name)                     => Some(name.value)
    case Term.ApplyType.After_4_6_0(inner, _)     => calledName(inner)
    case _                                        => None
  }

  private def encloses(outer: Tree, inner: Tree): Boolean = outer.pos.start <= inner.pos.start && inner.pos.end <= outer.pos.end

  /** A test body's TAIL: itself and, within it, the last statement of each block or wrapper it ends in. */
  private def tails(t: Tree): List[Tree] = t :: (t match {
    case block: Term.Block            => block.stats.lastOption.toList.flatMap(tails)
    case call: Term.Apply             => call.argClause.values.lastOption.toList.flatMap(tails)
    case function: Term.Function      => tails(function.body)
    case comprehension: Term.ForYield => tails(comprehension.body)
    case created: Term.NewAnonymous   => created.templ.body.stats.lastOption.toList.flatMap(tails)
    case _                            => Nil
  })

  private def statementsOf(argument: Tree): Seq[Tree] = argument match {
    case block: Term.Block => block.stats
    case other             => Seq(other)
  }

  /** Whether a statement asserts: an infix matcher, an assertion call, or one of them applied further. */
  private def isAssertion(statement: Tree): Boolean = statement match {
    case infix: Term.ApplyInfix => MatcherWords(infix.op.value) || isAssertion(infix.lhs)
    case call: Term.Apply       => calledName(call.fun).exists(AssertionCalls) || isAssertion(call.fun)
    case typed: Term.ApplyType  => calledName(typed.fun).exists(AssertionCalls)
    case select: Term.Select    => isAssertion(select.qual)
    case _                      => false
  }
}
