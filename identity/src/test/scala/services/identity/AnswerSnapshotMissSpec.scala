package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{PinConstraints, TitleDecorations}
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

/** Strict mode (docs/design/resolver-answer-snapshot.md, stage 3): stage A decides over the answers its rounds gathered
 *  and nothing else. A read of a question they did not gather -- here a venue page of a listing the resolve never
 *  walked -- is a fault of the code, never asked behind the decision's back: it fails. */
class AnswerSnapshotMissSpec extends AnyFlatSpec with Matchers {

  private val normalizer  = SingleCountryNormalizer.titleNormalizer
  private val calibration = IdentityCalibration.fromResource("services/identity/test-calibration.json").get

  "a read outside the rounds" should "fail: no answer stands for a question the rounds did not gather" in {
    val corpus            = GeneratedIdentityCorpus.standard(1L, normalizer)
    val (walked, outside) = corpus.listings.sorted.distinctBy(_.key).splitAt(24)
    val stages = new ResolveStages(walked, corpus.lookups, normalizer, ResolveInputs(PinConstraints(Nil), calibration, TitleDecorations.None))
    thePoint {
      an[IllegalStateException] should be thrownBy stages.generation.pagePending(outside.head)
    }
  }
}
