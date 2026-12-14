package services.auth

import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.facebook.AppUsage

class FacebookUsageReportSpec extends AnyFlatSpec with Matchers {
  "the Facebook usage report" should "say nothing for no hold, info for a hold, a warning for a failed write" in {
    val usage = AppUsage(97)
    FacebookUsageReporting.holdReport(usage, Success(None)) shouldBe None
    val held = FacebookUsageReporting.holdReport(usage, Success(Some(java.time.Instant.parse("2026-01-01T00:00:00Z"))))
    held should matchPattern { case Some(FacebookUsageReporting.Notice.Info(_)) => }
    held.map(_.text).get should include("97%")
    val failed = FacebookUsageReporting.holdReport(usage, Failure(new RuntimeException("db down")))
    failed should matchPattern { case Some(FacebookUsageReporting.Notice.Warning(_)) => }
    failed.map(_.text).get should include("db down")
  }
}
