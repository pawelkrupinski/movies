package services.cinemas.roster

import io.prometheus.metrics.model.registry.PrometheusRegistry
import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The boot's ERROR for a distinct-venue pair naming a venue no roster holds, which infra's WorkerErrorLogRate counts: someone
 *  must update the pair list after a roster regeneration. `scrapers`' own tests have no log capture, so it is asserted here. */
class CopiedFeedDetectorErrorLogSpec extends AnyFlatSpec with Matchers {
  private val detector = new CopiedFeedDetector(CopiedFeedDetector.gauge(new PrometheusRegistry()), Country.Poland, Set.empty, _root_.tools.ThreadPools.Unmanaged)

  "a pair naming venues on no roster" should "be logged at ERROR with the names, and none when every name resolved" in {
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[CopiedFeedDetector].getName) {
      detector.sayUnresolved(Nil)
      detector.sayUnresolved(Seq("Gone Cinema", "Lost Screen"))
    }
    thePoint {
      lines shouldBe Seq("DistinctVenuePairs: 2 venue name(s) on no roster, their pairs ignored: Gone Cinema, Lost Screen")
    }
  }
}
