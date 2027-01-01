package services.facebook

import clients.tools.{FailingHttpFetch, FixedReplyHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{HttpFetch, HttpReply, HttpStatusException}

import java.time.{Clock, Instant, ZoneOffset}

/** A Facebook sign-in's Graph calls: each reply's (or refusal's) `X-App-Usage` header reaches the brake on the fleet's
 *  re-scrapes, which share the app's allowance with them. The headers come from `RealHttpFetch`'s own reply
 *  (`RealHttpFetchSpec` reads them off a real exchange); here a fetch answers with them. */
class FacebookUsageReportingSpec extends AnyFlatSpec with Matchers {
  private val Now = Instant.parse("2026-10-15T06:00:00Z")
  private val AtCeiling = s"""{"call_count":${FacebookUsageBrake.UsageCeiling},"total_time":3,"total_cputime":2}"""

  private def usageHeader(value: String) = Map("x-app-usage" -> List(value))

  /** A fetch answering every GET with `status`, `body` and `headers`: a 2xx as a reply, anything else as the refusal. */
  private def answering(status: Int, body: String, headers: Map[String, List[String]]): HttpFetch =
    if status / 100 == 2 then new FixedReplyHttpFetch(HttpReply(body, headers = headers))
    else new FailingHttpFetch((method, url) => new HttpStatusException(status, method, url, None, headers))

  private final class Fixture(status: Int, body: String, headers: Map[String, List[String]], failing: Boolean = false) {
    val held = collection.mutable.Buffer.empty[Instant]
    val fetch = new FacebookUsageReporting(answering(status, body, headers), new FacebookUsageBrake(new FacebookSlots {
      def holdSlots(until: Instant): Unit = if failing then throw new IllegalStateException("fleet database down") else held += until
    }, Clock.fixed(Now, ZoneOffset.UTC)))
  }

  "A sign-in's Graph call at the ceiling" should "answer the body and hold the fleet's re-scrapes" in {
    val f = new Fixture(200, """{"id":"42"}""", usageHeader(AtCeiling))
    f.fetch.get("https://graph.facebook.com/me?fields=id") shouldBe """{"id":"42"}"""
    f.held shouldBe Seq(Now.plusMillis(FacebookUsageBrake.UsageHold.toMillis))
  }

  "A POST or a GET with headers at the ceiling" should "answer the body and hold the fleet's re-scrapes too" in {
    val f = new Fixture(200, "{}", usageHeader(AtCeiling))
    f.fetch.post("https://graph.facebook.com/oauth/access_token", "code=1", "application/x-www-form-urlencoded") shouldBe "{}"
    f.fetch.get("https://graph.facebook.com/me", Map("Authorization" -> "Bearer t")) shouldBe "{}"
    f.held should have size 2
  }

  "One under the ceiling" should "hold nothing" in {
    val f = new Fixture(200, "{}", usageHeader("""{"call_count":10}"""))
    f.fetch.get("https://graph.facebook.com/me")
    f.held shouldBe empty
  }

  "A refusal" should "throw its status, after reporting the usage it carries" in {
    val f = new Fixture(403, """{"error":{"code":4}}""", usageHeader("""{"call_count":104}"""))
    (the[HttpStatusException] thrownBy f.fetch.get("https://graph.facebook.com/me")).code shouldBe 403
    f.held should have size 1
  }

  "A hold the fleet database cannot take" should "not fail the sign-in" in {
    val f = new Fixture(200, "{}", usageHeader(AtCeiling), failing = true)
    f.fetch.get("https://graph.facebook.com/me") shouldBe "{}"
  }

  "A reply with no usage header" should "hold nothing" in {
    val f = new Fixture(200, "{}", Map.empty)
    f.fetch.get("https://graph.facebook.com/me") shouldBe "{}"
    f.held shouldBe empty
  }

  "Recorded usage headers" should "report the same percentages as the old transport read from the wire" in {
    val recorded = Seq(
      """{"call_count":28,"total_time":91,"total_cputime":25}""" -> Some(91),
      """{"call_count":100}""" -> Some(100),
      """{"call_count":"99","total_time":40,"total_cputime":null}""" -> Some(40),
      """{}""" -> None)
    recorded.foreach { case (header, percent) =>
      AppUsage.ofHeaders(usageHeader(header)) shouldBe percent.map(AppUsage(_))
    }
  }
}
