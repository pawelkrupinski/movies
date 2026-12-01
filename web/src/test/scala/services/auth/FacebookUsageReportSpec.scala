package services.auth

import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.facebook.AppUsage

class FacebookUsageReportSpec extends AnyFlatSpec with Matchers {
  "the Facebook usage report" should "say nothing for no hold, info for a hold, a warning for a failed write" in {
    val usage = AppUsage(97)
    FacebookGraphFetch.holdReport(usage, Success(None)) shouldBe None
    val held = FacebookGraphFetch.holdReport(usage, Success(Some(java.time.Instant.parse("2026-01-01T00:00:00Z"))))
    held.map(_._1) shouldBe Some(false)
    held.map(_._2).get should include("97%")
    val failed = FacebookGraphFetch.holdReport(usage, Failure(new RuntimeException("db down")))
    failed.map(_._1) shouldBe Some(true)
    failed.map(_._2).get should include("db down")
  }
}
