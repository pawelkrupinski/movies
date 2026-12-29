package tools

import clients.tools.{ConstantHttpFetch, FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/**
 * How a fallback chain behaves while it is working normally.
 *
 * Falling through is the design, not an incident. The convergence legs put a
 * recorded-fixture backend in front of a cache-or-live one, and roughly half a
 * country's films never resolve — every one of those misses the fixture layer by
 * construction, because a 404 leaves no response to record, and is then answered
 * from the remembered-verdict cache in the same millisecond.
 *
 * Logged at WARN, that produced thousands of nine-line warnings per run listing
 * every candidate fixture path tried, on a run that was making no network calls at
 * all and had nothing wrong with it. It reads as a broken cache — it was reported as
 * one — and it buries the warnings that do matter.
 */
class FallbackHttpFetchLoggingSpec extends AnyFlatSpec with Matchers {

  /** Unique per test, so the chain's per-URL state is never shared between tests. */
  private def uniqueUrl(label: String): String =
    s"https://fallback-logging-spec.test/$label-${java.util.UUID.randomUUID()}"

  private def failing(message: String): HttpFetch =
    new FailingHttpFetch((_, _) => new java.io.FileNotFoundException(message))

  private val answering: HttpFetch = new ConstantHttpFetch("answer")

  "a fallback chain" should "answer from a later backend when an earlier one fails" in {
    val chain = new FallbackHttpFetch(Seq("fixtures" -> failing("no fixture file"), "cache-or-live" -> answering), _root_.tools.SpecStopwatch.Frozen)

    thePoint {
      chain.get(uniqueUrl("answered")) shouldBe "answer"
    }
  }

  /**
   * A definitive 404 from the last backend must reach the caller AS a 404.
   *
   * Wrapped in the composite `RuntimeException`, it stopped looking like one:
   * `ReadOutcome.classify` keys on the typed `HttpStatusException`, which the
   * composite is not, so an answer was booked as a failed read. Metacritic and Rotten Tomatoes probe ~20 candidate slugs of which
   * at most one exists, so the first losing probe then aborted the whole ladder --
   * a convergence leg came out with Metacritic 17 and RT 73 against production's
   * 308 and 354.
   */
  it should "propagate a last-backend NOT FOUND instead of burying it in a composite failure" in {
    val chain = new FallbackHttpFetch(Seq(
      "fixtures" -> new ScriptedByUrlHttpFetch(url => throw new java.io.FileNotFoundException("no fixture for " + url)),
      "live" -> new ScriptedByUrlHttpFetch(url => throw new HttpStatusException(404, "GET", url, None))), _root_.tools.SpecStopwatch.Frozen)

    // The shape the slug ladders depend on: absent, not broken.
    ReadOutcome.of(chain.get("https://www.metacritic.com/movie/nope")).toOptionOrThrow shouldBe None
  }

  // ...while a genuine outage still reads as one, so a dead upstream can never be
  // mistaken for "this film has no page" -- the distinction ReadOutcome exists for.
  it should "still report a composite failure when the last backend did not answer" in {
    val chain = new FallbackHttpFetch(Seq(
      "fixtures" -> new ScriptedByUrlHttpFetch(_ => throw new java.io.FileNotFoundException("no fixture")),
      "live" -> new ScriptedByUrlHttpFetch(url => throw new HttpStatusException(503, "GET", url, None))), _root_.tools.SpecStopwatch.Frozen)

    a [RuntimeException] should be thrownBy
      ReadOutcome.of(chain.get("https://www.metacritic.com/movie/nope")).toOptionOrThrow
  }

  private def status(code: Int): HttpFetch =
    new FailingHttpFetch((method, url) => new HttpStatusException(code, method, url, None))

  private def askFailing(chain: HttpFetch, url: String, times: Int): Unit =
    (1 to times).foreach(_ => a [RuntimeException] should be thrownBy chain.get(url))

  it should "throw a failure repeated identically on every ask, every time" in {
    val chain = new FallbackHttpFetch(Seq("fixtures" -> failing("no fixture file"), "live" -> status(403)), _root_.tools.SpecStopwatch.Frozen)
    val url   = uniqueUrl("repeated")

    thePoint {
      (1 to 50).foreach { _ =>
        val thrown = the [RuntimeException] thrownBy chain.get(url)
        thrown.getMessage should include ("HTTP 403")
        thrown.getMessage should include ("no fixture file")
      }
    }
  }

  it should "answer once the URL recovers, and fail again if it then fails again" in {
    var up    = false
    val live  = new ScriptedByUrlHttpFetch(url => if up then "answer" else throw new HttpStatusException(403, "GET", url, None))
    val chain = new FallbackHttpFetch(Seq("fixtures" -> failing("no fixture file"), "live" -> live), _root_.tools.SpecStopwatch.Frozen)
    val url   = uniqueUrl("recovered")

    askFailing(chain, url, 3)
    up = true
    chain.get(url) shouldBe "answer"
    up = false
    askFailing(chain, url, 3)
  }

  it should "track at most maxEntries URLs" in {
    val log   = new RepeatedFailureLog(play.api.Logger(classOf[FallbackHttpFetch]), RepeatedFailureLog.Settings(maxEntries = 2), _root_.tools.SpecStopwatch.Frozen)
    val urls  = (1 to 3).map(i => uniqueUrl(s"bounded-$i"))

    (1 to 2).foreach(_ => urls.foreach(u => log.failed(u, s"failed $u")))

    log.tracked shouldBe 2
  }

  // A convergence fill signs a TMDB gap with the lane's real key (`FillCredentials`) and asks it through this chain
  // (`MissingFixtureFill.route`): every message it throws about the URL reaches public CI log.
  it should "never write a URL's credential into the failure it throws" in {
    val chain = new FallbackHttpFetch(Seq(
      "direct" -> new FailingHttpFetch((_, url) => new java.io.IOException(s"timed out asking $url")),
      "proxy"  -> new FailingHttpFetch((_, url) => new java.io.IOException(s"tunnel refused for $url"))), _root_.tools.SpecStopwatch.Frozen)
    val url = s"${uniqueUrl("signed")}?query=heat&api_key=s3cr3t-tmdb-key"

    val thrown = the [RuntimeException] thrownBy chain.get(url)

    thrown.getMessage should not include "s3cr3t-tmdb-key"
    // ...while still naming the request, its credential masked.
    thrown.getMessage should include ("query=heat&api_key=***")
  }

  // Flicks, 2026-10-29..11-12: a stalling origin opened the direct leg's breaker, and every chunk URL asked
  // while it stayed open warned its own nine-line "All 2 backends failed ... circuit open for www.flicks.us
  // (59957ms before half-open)" -- 2,135 of them, one per URL, the detail differing only in the URL and the
  // countdown. An open circuit is the HOST down, not the URL: one warning for the host's incident, its
  // repeats counted, and one line when the host answers again.
  it should "fail every URL while one of its legs is circuit-open, and answer once the host does" in {
    val host  = s"open-circuit-${java.util.UUID.randomUUID()}.test"
    var open  = true
    val proxy = new FailingHttpFetch((_, _) => new java.net.http.HttpTimeoutException("request timed out"))
    var left  = 60000L
    val direct = new ScriptedByUrlHttpFetch(_ =>
      if open then { left -= 7; throw new CircuitOpenException(host, left, Some("HttpTimeoutException: request timed out")) }
      else "answer")
    val chain = new FallbackHttpFetch(Seq("proxy" -> proxy, "fallback" -> direct), _root_.tools.SpecStopwatch.Frozen)

    (1 to 40).foreach(i => an [AllBackendsFailedException] should be thrownBy chain.get(s"https://$host/cinema/sessions/v/day-$i/"))
    open = false
    thePoint {
      chain.get(s"https://$host/cinema/sessions/v/day-41/") shouldBe "answer"
    }
  }
}
