package services.auth

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.facebook.{FacebookSlots, FacebookUsageBrake}
import tools.AnsweringHttpServer.answering
import tools.{HttpFetch, HttpReply, HttpStatusException, RealHttpFetch}

import java.time.{Clock, Instant, ZoneOffset}

/** A Facebook sign-in's Graph calls over real HTTP: each one's `X-App-Usage` reaches the brake on
 *  the fleet's re-scrapes, which share the app's allowance with them. */
class FacebookUsageReportingSpec extends AnyFlatSpec with Matchers {
  private val Now = Instant.parse("2026-10-15T06:00:00Z")
  private val AtCeiling = s"""{"call_count":${FacebookUsageBrake.UsageCeiling},"total_time":3,"total_cputime":2}"""

  private final class Fixture(failing: Boolean = false) {
    val held = collection.mutable.Buffer.empty[Instant]
    val fetch = new FacebookUsageReporting(new RealHttpFetch(), new FacebookUsageBrake(new FacebookSlots {
      def holdSlots(until: Instant): Unit = if (failing) throw new IllegalStateException("fleet database down") else held += until
    }, Clock.fixed(Now, ZoneOffset.UTC)))
  }

  "A sign-in's Graph call at the ceiling" should "answer the body and hold the fleet's re-scrapes" in {
    val f = new Fixture
    answering(200, """{"id":"42"}""", Map("X-App-Usage" -> AtCeiling)) { endpoint =>
      f.fetch.get(s"${endpoint}me?fields=id") shouldBe """{"id":"42"}"""
    }
    f.held shouldBe Seq(Now.plusMillis(FacebookUsageBrake.UsageHold.toMillis))
  }

  "One under the ceiling" should "hold nothing" in {
    val f = new Fixture
    answering(200, "{}", Map("x-app-usage" -> """{"call_count":10}""")) { endpoint => f.fetch.get(endpoint.toString) }
    f.held shouldBe empty
  }

  "A refusal" should "throw its status, after reporting the usage it carries" in {
    val f = new Fixture
    answering(403, """{"error":{"code":4}}""", Map("x-app-usage" -> """{"call_count":104}""")) { endpoint =>
      (the[HttpStatusException] thrownBy f.fetch.get(endpoint.toString)).code shouldBe 403
    }
    f.held should have size 1
  }

  "A hold the fleet database cannot take" should "not fail the sign-in" in {
    val f = new Fixture(failing = true)
    answering(200, "{}", Map("x-app-usage" -> AtCeiling)) { endpoint => f.fetch.get(endpoint.toString) shouldBe "{}" }
  }

  "A reply's recorded usage headers" should "report the same percentages as the old transport read from the wire" in {
    val recorded = Seq(
      """{"call_count":28,"total_time":91,"total_cputime":25}""" -> Some(91),
      """{"call_count":100}""" -> Some(100),
      """{"call_count":"99","total_time":40,"total_cputime":null}""" -> Some(40),
      """{}""" -> None)
    recorded.foreach { case (header, percent) =>
      services.facebook.AppUsage.ofHeaders(HttpReply("{}", headers = Map("x-app-usage" -> List(header))).headers) shouldBe percent.map(services.facebook.AppUsage(_))
    }
  }

  "A decorated fetch's reply headers" should "reach the report, whatever the case of their name" in {
    val stub = new HttpFetch {
      def get(url: String): String = ""
      def post(url: String, body: String, contentType: String): String = ""
      override def getReply(url: String, headers: Map[String, String]): HttpReply =
        HttpReply("{}", headers = Map("x-app-usage" -> List(AtCeiling)))
    }
    val held = collection.mutable.Buffer.empty[Instant]
    val reporting = new FacebookUsageReporting(stub, new FacebookUsageBrake(new FacebookSlots {
      def holdSlots(until: Instant): Unit = held += until
    }, Clock.fixed(Now, ZoneOffset.UTC)))
    reporting.get("https://graph.facebook.com/me") shouldBe "{}"
    held shouldBe Seq(Now.plusMillis(FacebookUsageBrake.UsageHold.toMillis))
  }
}
