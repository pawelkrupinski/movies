package tools

import java.io.IOException
import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

import clients.tools.{FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The small decisions of the http module no bigger spec reaches: a cache's weights, a shard's key, the outcome and
 *  the classes of a status, the options of a JVM policy, the memo's headers rule and a retried call's line. */
class SmallSurvivorsSpec extends AnyFlatSpec with Matchers {

  private def weightOf(outcome: CachingDetailFetch.Outcome): Int = CachingDetailFetch.RetainedBytes.weigh("k", outcome)

  "a cached body" should "weigh a byte a char while every char fits Latin-1, two once one does not, and at least 1" in {
    weightOf(CachingDetailFetch.Body("abcde")) shouldBe 5
    weightOf(CachingDetailFetch.Body("abc\u00FF")) shouldBe 4      // 0xFF still fits Latin-1
    weightOf(CachingDetailFetch.Body("abc\u0100")) shouldBe 8      // 0x100 does not: every char costs two
    weightOf(CachingDetailFetch.Body("żółw")) shouldBe 8
    weightOf(CachingDetailFetch.Body("")) shouldBe 1
    thePoint {
      weightOf(CachingDetailFetch.Gone(404)) shouldBe 1
    }
  }

  "a sticky shard" should "refuse to be built over no shard" in {
    the[IllegalArgumentException] thrownBy new StickyShardHttpFetch(IndexedSeq.empty) should have message
      "requirement failed: StickyShardHttpFetch needs at least one shard"
  }

  it should "key a URL by its host and path, query left out, and an unparseable one by itself" in {
    StickyShardHttpFetch.hostAndPath("https://a.test/x/y?q=1#top") shouldBe "a.test/x/y"
    StickyShardHttpFetch.hostAndPath("https://a.test") shouldBe "a.test"
    StickyShardHttpFetch.hostAndPath("not a url") shouldBe "not a url"
    StickyShardHttpFetch.hostAndPath("/only/a/path?q=1") shouldBe "/only/a/path"
    StickyShardHttpFetch.hostAndPath("mailto:a@b.test") shouldBe ""      // an opaque URI names neither a host nor a path
  }

  "a read outcome" should "say whether it failed, and how it reads in a log line" in {
    val answered = ReadOutcome.of("body")
    val absent   = ReadOutcome.of[String](throw new HttpStatusException(404, "GET", "https://a.test/", None))
    val failed   = ReadOutcome.of[String](throw new IOException("reset"))
    answered.isFailed shouldBe false
    absent.isFailed shouldBe false
    failed.isFailed shouldBe true
    answered.explain shouldBe "answered"
    absent.explain should startWith("absent: ")
    failed.explain should startWith("failed: ")
  }

  "an unexpected body's excerpt" should "be its first 120 characters, spaces collapsed" in {
    val body = "a  b " + "x" * 200
    val excerpt = UnexpectedBodyException.excerptOf(body)
    excerpt should startWith("a b x")
    excerpt.length should be <= 120
    UnexpectedBodyException.excerptOf("y" * 300) shouldBe "y" * 120
  }

  "an HTTP status" should "count as a 5xx from 500 to 599, and as neither 4xx nor 5xx outside them" in {
    def classified(code: Int) = HttpOutcome.classify(new HttpStatusException(code, "GET", "https://a.test/", None))
    classified(500) shouldBe HttpOutcome.Http5xx
    classified(599) shouldBe HttpOutcome.Http5xx
    classified(600) shouldBe HttpOutcome.Other
    classified(700) shouldBe HttpOutcome.Other
    classified(450) should not be HttpOutcome.Http5xx
  }

  "an issuer-fetching policy" should "name its JVM options, the location filter only when enabled" in {
    IssuerCertificateFetching.Disabled.jvmOptions shouldBe Seq("-Dcom.sun.security.enableAIAcaIssuers=false")
    IssuerCertificateFetching.Enabled.jvmOptions shouldBe Seq("-Dcom.sun.security.enableAIAcaIssuers=true", "-Dcom.sun.security.allowedAIALocations=any")
    IssuerCertificateFetching.Property shouldBe "com.sun.security.enableAIAcaIssuers"
    IssuerCertificateFetching.AllowedLocationsProperty shouldBe "com.sun.security.allowedAIALocations"
  }

  "a memoised fetch" should "answer a header-less read once and forward a read that carries headers every time" in {
    val asked = new AtomicInteger(0)
    val fetch = new MemoizedHttpFetch(new ScriptedByUrlHttpFetch(url => { asked.incrementAndGet(); s"body of $url" }))
    val url   = s"https://memo.test/${UUID.randomUUID()}"
    fetch.getReply(url, Map.empty).body shouldBe s"body of $url"
    fetch.getReply(url, Map.empty).body shouldBe s"body of $url"
    asked.get shouldBe 1
    fetch.getReply(url, Map("Authorization" -> "x")).body shouldBe s"body of $url"
    fetch.getReply(url, Map("Authorization" -> "x")).body shouldBe s"body of $url"
    asked.get shouldBe 3
  }

  "a retried GET" should "rethrow its last failure on exhaustion, with or without a message" in {
    val url     = s"https://retry.test/${UUID.randomUUID()}?api_key=SECRET"
    val nulls   = new RetryingHttpFetch(new FailingHttpFetch((_, _) => new java.net.ConnectException()), _ => ())
    a[java.net.ConnectException] should be thrownBy nulls.get(url)
    val naming  = new RetryingHttpFetch(new FailingHttpFetch((_, u) => new java.net.ConnectException(s"refused $u")), _ => ())
    thePoint {
      a[java.net.ConnectException] should be thrownBy naming.get(url)
    }
  }

  "a fallback chain's incident keys" should "tell asks apart by verb and masked URL, and by host while a leg's breaker is open" in {
    FallbackHttpFetch.keyOf("get", "https://a.test/x?api_key=SECRET") should (startWith("get https://a.test/x") and not include "SECRET")
    FallbackHttpFetch.hostKey("get", "https://a.test:8443/x") shouldBe "get host a.test"
    FallbackHttpFetch.hostKey("post", "not a url") shouldBe "post host not a url"
    val plain = List(new IOException("reset"))
    val open  = List(new IOException("reset"), new CircuitOpenException("a.test", 100, None))
    FallbackHttpFetch.incidentKey("get", "https://a.test/x", plain) shouldBe FallbackHttpFetch.keyOf("get", "https://a.test/x")
    thePoint {
      FallbackHttpFetch.incidentKey("get", "https://a.test/x", open) shouldBe "get host a.test"
    }
  }

  "a host policy" should "match the host itself and its sub-domains, never a host merely ending in its name, nor an unparseable URL" in {
    val policed = HostPolicies.requestTimeoutFor("https://metacritic.com/x")
    policed should not be HostPolicies.DefaultRequestTimeout
    HostPolicies.requestTimeoutFor("https://www.metacritic.com/x") shouldBe policed
    HostPolicies.requestTimeoutFor("https://notmetacritic.com/x") shouldBe HostPolicies.DefaultRequestTimeout
    HostPolicies.requestTimeoutFor("not a url") shouldBe HostPolicies.DefaultRequestTimeout
  }
}
