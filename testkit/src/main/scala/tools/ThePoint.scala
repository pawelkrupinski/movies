package tools

/** THE POINT OF A TEST, OPTIONAL (the owner, 2026-12-17; CLAUDE.md, "Tests: the commit gate"). Wrap the assertion(s) a test case exists
 *  to make in `thePoint { ... }`, as its LAST statement, once:
 *
 *  {{{
 *    import tools.ThePoint.thePoint
 *
 *    "a declined listing" should "keep its previous take" in {
 *      val take = resolve(listing)
 *      thePoint { take shouldBe previous }
 *    }
 *  }}}
 *
 *  It changes nothing when the test runs: the block is evaluated once, where it stands, and its value returned. The families
 *  measure (ratchets.quality.Families) reads the assertions inside it as the test's own point, no logic and no clone of a test member;
 *  every assertion outside it counts like any other code, so a secondary check repeated across tests is extracted into a
 *  domain helper. ratchets.quality.PointMarkers holds where it stands (one a test case, its last statement). An unmarked test has every
 *  assertion essential (a refactor weakens none); in a marked one only the assertions inside the marker are its point. */
object ThePoint {

  /** `expectations`, run once and returned: a marker for the measures, nothing else. */
  inline def thePoint[A](inline expectations: A): A = expectations
}
