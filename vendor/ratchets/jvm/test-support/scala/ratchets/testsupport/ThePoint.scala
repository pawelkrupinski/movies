package ratchets.testsupport

/** THE POINT OF A TEST. Wrap the assertions a test exists to make in `thePoint { ... }`: they stay inline, as every
  * test states its own expectations, and the family measure (ratchets.quality.Families) does not count their lines as
  * copies between the members of a family. Every assertion outside it -- a secondary check repeated across tests, such
  * as an e-mail's From/Name/To -- counts like any other code and may be extracted into a helper named for the domain.
  *
  * {{{
  *   import ratchets.testsupport.ThePoint.thePoint
  *
  *   "a declined deposit" should { "be refunded to its sender" in {
  *     ...
  *     thePoint {
  *       refunds.loneElement.address shouldBe sender
  *     }
  *   } }
  * }}}
  *
  * Three rules hold it: ONE marker per test case; the marker is the test case's LAST statement (or the last statement
  * of the wrapper that statement is: `eventually { ... }`, `for ... yield`); both refused by the point-markers measure
  * (ratchets.quality.PointMarkers). And a marked block copied from another test's marked block still counts: two tests
  * making the same point alike are a copy.
  *
  * It changes nothing when the test runs: the block is evaluated once, where it stands, and its value returned. The
  * measure honours it only in test sources; in a production member it has no effect.
  */
object ThePoint {

  /** `expectations`, run once and returned: a marker for the measure, nothing else. */
  inline def thePoint[A](inline expectations: A): A = expectations
}
