package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What production builds on `identity_traces`: the family index only, which a family's replace reads. The rule, film and
 *  blocker indexes served investigations read by hand and cost a write each (about 33 MB per prod database, 0 reads, measured
 *  2026-12-30): the local mirror builds them itself (scripts/local-mirror/mirror-indexes.js). */
class IdentityTraceIndexesSpec extends AnyFlatSpec with Matchers {
  "the identity trace store" should "declare the family index and no investigation index in production" in {
    val keys = MongoIdentityTraceStore.IndexModels.map(_.getKeys.toBsonDocument.toJson)
    thePoint { keys shouldBe Seq("""{"family": 1}""") }
  }
}
