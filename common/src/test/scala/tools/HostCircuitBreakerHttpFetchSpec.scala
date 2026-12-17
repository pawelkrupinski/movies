package tools

import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.http.HttpTimeoutException
import java.time.Instant
import scala.concurrent.duration._
import tools.ThePoint.thePoint

class HostCircuitBreakerHttpFetchSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val urlA = "https://restapi.helios.pl/api/cinema/x/screen/y"
  private val urlB = "https://api.themoviedb.org/3/movie/1"
  private val hostA = "restapi.helios.pl"

  private def timeout: String => String = _ => throw new HttpTimeoutException("timed out")
  private def serverError: String => String = url => throw new HttpStatusException(503, "GET", url, None)
  private def notFound: String => String = url => throw new HttpStatusException(404, "GET", url, None)
  private def tooManyRequests: String => String = url => throw new HttpStatusException(429, "GET", url, None)

  private def breaker(delegate: HttpFetch, clock: java.time.Clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))) =
    new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds, clock = clock)

  /** A breaker opening after 4 timeouts for 60 s whose reports `said` collects, over a delegate that times out, on a clock to move. */
  private def reportingBreaker() = {
    val said     = scala.collection.mutable.ListBuffer.empty[String]
    val delegate = new RequestLoggingHttpFetch(timeout)
    val clock    = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds,
      clock = clock, report = Some(message => { said += message; () }))
    (said, delegate, clock, cb)
  }

  /** A breaker (four failures to open, a minute's cooldown) over a logging delegate, on a hand-moved clock, opened by four timeouts at `urlA`. */
  private def breakerOpenedBy4Timeouts() = {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val clock    = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val cb       = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds, clock = clock)
    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    (delegate, clock, cb)
  }

  "the breaker" should "open after the failure threshold and then fast-fail WITHOUT touching the wire" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate)
    // The first 4 calls all reach the delegate and time out; the 4th trips it open.
    thePoint {
      (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      delegate.calls shouldBe 4
      cb.openRemainingMillis(hostA) should be > 0L
      // Now open: the next call fails fast and the delegate is NOT called again —
      // this is the whole point (a dead host stops costing even its short timeout).
      a[CircuitOpenException] should be thrownBy cb.get(urlA)
      delegate.calls shouldBe 4
    }
  }

  // An open breaker otherwise erases the only useful fact about the outage: every
  // caller reports "circuit open for X", the real error never reaches uptime again,
  // and why the host went away has to be rediscovered by hand. It took a full
  // investigation to learn that Kino Wybrzeże's TLS certificate had expired — which
  // its very first failure had said plainly, before the breaker began swallowing it.
  it should "carry the failure that opened it, so a blocked host still says why" in {
    val expiredCert: String => String = _ =>
      throw new javax.net.ssl.SSLHandshakeException("PKIX path validation failed: validity check failed")
    val delegate = new RequestLoggingHttpFetch(expiredCert)
    val cb = breaker(delegate)
    (1 to 4).foreach(_ => a[javax.net.ssl.SSLHandshakeException] should be thrownBy cb.get(urlA))

    val blocked = intercept[CircuitOpenException](cb.get(urlA))
    thePoint {
      blocked.lastFailure.value should include("SSLHandshakeException")
      blocked.lastFailure.value should include("validity check failed")
      blocked.getMessage should include(s"circuit open for $hostA")   // the original shape is preserved
      blocked.getMessage should include("last failure: ")
    }
  }

  // A request refused before it was sent — a hermetic replay's leaf — says nothing about the host. Counted
  // as a failure it opened the host's breaker after four, and every later request was answered "circuit
  // open" above the leaf that names what is missing (run 37597662228).
  it should "neither trip nor reset on a request that was never sent" in {
    val neverSent: String => String = url => throw new java.io.IOException(s"refused $url") with NeverSent
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate)
    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = neverSent
    thePoint {
      (1 to 10).foreach(_ => an[java.io.IOException] should be thrownBy cb.get(urlA))
      delegate.calls shouldBe 13
      cb.openRemainingMillis(hostA) shouldBe 0L
      withClue("the refusals must not have cleared the three real failures: ") {
        delegate.respond = timeout
        a[HttpTimeoutException] should be thrownBy cb.get(urlA)
        cb.openRemainingMillis(hostA) should be > 0L
      }
    }
  }

  // A pacer wired inside the breaker turns a request back with a CircuitOpenException (HostWait.deferredPast): our own
  // queue, no word from the host. Counted as a failure it opened the breaker on a host that had not failed once
  // (run 47441897331's Wikidata asks).
  it should "not count our own pace's turned-back request as the host failing, yet still open on real failures" in {
    val paceRefusal: String => String = _ => throw new CircuitOpenException(hostA, 5000L, Some("the pace for this host"))
    val delegate = new RequestLoggingHttpFetch(paceRefusal)
    val cb = breaker(delegate)
    (1 to 10).foreach(_ => a[CircuitOpenException] should be thrownBy cb.get(urlA))
    delegate.calls shouldBe 10
    cb.openRemainingMillis(hostA) shouldBe 0L
    delegate.respond = timeout
    thePoint {
      (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) should be > 0L
      delegate.calls shouldBe 14
    }
  }

  // A call its CALLER abandoned (AdaptiveTimeoutScraper interrupting an overrun scrape) is no answer from the host
  // either. Taken as one, it cleared the failures already counted, and an interrupted half-open probe closed the
  // breaker on a host that had not answered at all.
  it should "neither trip nor reset on a call its caller interrupted, sync or async" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate)
    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => throw new InterruptedException()
    (1 to 5).foreach(_ => an[InterruptedException] should be thrownBy cb.get(urlA))
    val cancelled = cb.getAsync(urlA)
    thePoint {
      an[Exception] should be thrownBy cancelled.join()
      cb.openRemainingMillis(hostA) shouldBe 0L
      withClue("the interrupts must not have cleared the three real failures: ") {
        delegate.respond = timeout
        a[HttpTimeoutException] should be thrownBy cb.get(urlA)
        cb.openRemainingMillis(hostA) should be > 0L
      }
    }
  }

  // A fatal error (a StackOverflowError in a parse, a LinkageError off a stale class) is this JVM failing, not the host
  // answering: caught as Throwable, it fell to the "the host answered" branch, cleared the counted failures and
  // closed the breaker on a half-open probe the host had said nothing to.
  it should "neither trip nor reset on a fatal error, which is the JVM's and no answer from the host" in {
    val clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate, clock)
    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => throw new StackOverflowError()
    a[StackOverflowError] should be thrownBy cb.get(urlA)
    withClue("the fatal error must not have cleared the three real failures: ") {
      delegate.respond = timeout
      a[HttpTimeoutException] should be thrownBy cb.get(urlA)
      cb.openRemainingMillis(hostA) should be > 0L
    }
    clock.advanceSeconds(61)          // cooldown elapsed → this call is the probe
    delegate.respond = _ => throw new LinkageError("stale class")
    thePoint {
      a[LinkageError] should be thrownBy cb.get(urlA)
      withClue("a probe ended by a fatal error has not seen the host answer: ")(
        cb.openRemainingMillis(hostA) should be > 0L)
    }
  }

  it should "stay closed below the threshold" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate)
    thePoint {
      (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) shouldBe 0L
    }
  }

  it should "reset the failure count on a successful round-trip" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate)
    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => "ok"
    cb.get(urlA) shouldBe "ok"              // success clears the 3 accrued failures
    delegate.respond = timeout
    thePoint {
      (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) shouldBe 0L // 3 fresh failures, still under threshold — proves no carry-over
    }
  }

  it should "trip on 5xx but NOT on a 404 (the host answering, not host trouble)" in {
    val notFoundCb = breaker(new RequestLoggingHttpFetch(notFound))
    (1 to 8).foreach(_ => a[HttpStatusException] should be thrownBy notFoundCb.get(urlA))
    notFoundCb.openRemainingMillis(hostA) shouldBe 0L // 8 × 404 never opens

    val serverErrCb = breaker(new RequestLoggingHttpFetch(serverError))
    thePoint {
      (1 to 4).foreach(page => a[HttpStatusException] should be thrownBy serverErrCb.get(s"$urlA/$page"))
      serverErrCb.openRemainingMillis(hostA) should be > 0L // 503 on 4 pages opens
    }
  }

  // Iluzjon (2026-10-29..11-12): one film page, `filmy/info/1757`, answered 500 on every ask while the rest of the
  // site served. The retry layer asks each failing page three times, each try through this breaker, so that one page
  // alone made the four consecutive failures that opened the HOST, every six hours, blocking the healthy pages
  // behind it. A server error is the host ANSWERING about that page: a page counts once until the host answers.
  it should "count a page's repeating server error once, so one broken page never opens the host" in {
    val broken   = s"$urlA/1757"
    val delegate = new RequestLoggingHttpFetch(url => if (url == broken) throw new HttpStatusException(500, "GET", url, None) else "ok")
    val cb       = breaker(delegate)
    thePoint {
      (1 to 10).foreach(_ => a[HttpStatusException] should be thrownBy cb.get(broken))
      cb.openRemainingMillis(hostA) shouldBe 0L
      cb.get(s"$urlA/1758") shouldBe "ok"
      delegate.calls shouldBe 11 // every ask of the broken page reached the wire: it is the page failing, not the host

      withClue("timeouts are the host's, whichever page they hang on: ") {
        delegate.respond = timeout
        (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(broken))
        cb.openRemainingMillis(hostA) should be > 0L
      }
    }
  }

  it should "still open on server errors from as many pages as its threshold, a repeat between them not counted" in {
    val cb = breaker(new RequestLoggingHttpFetch(serverError))
    thePoint {
      Seq(1, 1, 2, 2, 3, 3).foreach(page => a[HttpStatusException] should be thrownBy cb.get(s"$urlA/$page"))
      cb.openRemainingMillis(hostA) shouldBe 0L
      a[HttpStatusException] should be thrownBy cb.get(s"$urlA/4")
      cb.openRemainingMillis(hostA) should be > 0L
    }
  }

  // Flicks (2026-12-02 from ~15:25Z): www.flicks.co.uk answered 403 to every page, direct and through the residential
  // proxy, and the UK worker kept sending ~1,600 requests an hour into the block (9,914 in six hours, each page asked
  // three times) while uptime saw only scattered "HTTP 403" lines. A 403 on page after page is the host refusing us,
  // like a sustained 429; one forbidden page is the host answering about that page, like a 5xx, so it counts once.
  it should "open on 403s from as many pages as its threshold, but never on one forbidden page" in {
    val forbiddenPage = s"$urlA/private"
    val onePage = new RequestLoggingHttpFetch(url => if (url == forbiddenPage) throw new HttpStatusException(403, "GET", url, None) else "ok")
    val onePageCb = breaker(onePage)
    (1 to 10).foreach(_ => a[HttpStatusException] should be thrownBy onePageCb.get(forbiddenPage))
    onePageCb.openRemainingMillis(hostA) shouldBe 0L

    val blocked = breaker(new RequestLoggingHttpFetch(url => throw new HttpStatusException(403, "GET", url, None)))
    thePoint {
      (1 to 4).foreach(page => a[HttpStatusException] should be thrownBy blocked.get(s"$urlA/$page"))
      blocked.openRemainingMillis(hostA) should be > 0L
      a[CircuitOpenException] should be thrownBy blocked.get(s"$urlA/5")
    }
  }

  it should "trip on SUSTAINED 429 — a host refusing us, unlike other 4xx" in {
    // Filmstarts (2026-07-18) answered every request 429 for hours. Without this
    // the breaker never opened (429 is a 4xx) and the worker kept firing ~14k
    // guaranteed-rejected requests an hour at a host that had said stop.
    val cb = breaker(new RequestLoggingHttpFetch(tooManyRequests))
    thePoint {
      (1 to 4).foreach(_ => a[HttpStatusException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) should be > 0L
    }
  }

  it should "NOT trip on a 429 that recovers — transient backpressure isn't a refusal" in {
    // TMDB throttles a burst then serves the retry; ThrottledHttpFetch's gate
    // handles that, and the success must clear the accrued 429s so an ordinary
    // rate-limit blip never costs the host a 60s blackout.
    val delegate = new RequestLoggingHttpFetch(tooManyRequests)
    val cb = breaker(delegate)
    (1 to 3).foreach(_ => a[HttpStatusException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => "ok"
    cb.get(urlA) shouldBe "ok"
    delegate.respond = tooManyRequests
    thePoint {
      (1 to 3).foreach(_ => a[HttpStatusException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) shouldBe 0L // no carry-over across the success
    }
  }

  it should "go half-open after the cooldown and close again on a success" in {
    val (delegate, clock, cb) = breakerOpenedBy4Timeouts()
    cb.openRemainingMillis(hostA) should be > 0L
    clock.advanceSeconds(61) // cooldown elapsed → half-open
    cb.openRemainingMillis(hostA) shouldBe 0L
    delegate.respond = _ => "ok"
    val callsBefore = delegate.calls
    thePoint {
      cb.get(urlA) shouldBe "ok"               // the trial call reaches the wire and succeeds
      delegate.calls shouldBe callsBefore + 1
      cb.openRemainingMillis(hostA) shouldBe 0L // closed
    }
  }

  // The identity questions that failed against a host are asked again the moment it is back (the owner, 2026-10-24),
  // which needs the breaker to say so: until then a close was a log line only.
  it should "tell its listener once that a host opened, and once that it closed after a successful half-open probe" in {
    import HostCircuitBreakerHttpFetch.Transition
    val delegate = new RequestLoggingHttpFetch(timeout)
    val clock    = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val heard    = scala.collection.mutable.Buffer.empty[(String, Transition)]
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds, clock = clock,
      onTransition = (host, transition) => { heard += host -> transition; () })
    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    a[CircuitOpenException] should be thrownBy cb.get(urlA)
    clock.advanceSeconds(61)
    a[HttpTimeoutException] should be thrownBy cb.get(urlA) // the probe fails: re-opened, not news to the listener
    clock.advanceSeconds(121) // for twice the cooldown
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"
      cb.get(urlA) shouldBe "ok"
      heard.toSeq shouldBe Seq(hostA -> Transition.Opened, hostA -> Transition.Closed)
    }
  }

  it should "tell its listener a host answered after failures too few to open it, and nothing for a clean answer" in {
    import HostCircuitBreakerHttpFetch.Transition
    val delegate = new RequestLoggingHttpFetch(timeout)
    val heard    = scala.collection.mutable.Buffer.empty[(String, Transition)]
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds,
      clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z")), onTransition = (host, transition) => { heard += host -> transition; () })
    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"
      cb.get(urlA) shouldBe "ok"
      cb.getAsync(urlB).join() shouldBe "ok"
      heard.toSeq shouldBe Seq(hostA -> Transition.Answered(3))
    }
  }

  // A timeout names no host: an ask that has to say which host it failed against reads the one its failure carries.
  it should "mark each failure with the host it was asked of, sync or async, once" in {
    val cb = breaker(new RequestLoggingHttpFetch(timeout))
    val failed = intercept[HttpTimeoutException](cb.get(urlA))
    RequestedHost.of(failed) shouldBe Some(hostA)
    val async = intercept[java.util.concurrent.CompletionException](cb.getAsync(urlB).join())
    RequestedHost.of(async.getCause) shouldBe Some("api.themoviedb.org")
    RequestedHost.mark(failed, "x.example")                                       // an outer breaker's: the innermost's stays
    thePoint {
      RequestedHost.of(failed) shouldBe Some(hostA)
      failed.getSuppressed should have size 1
    }
  }

  it should "keep a request's answer when its listener throws" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds,
      clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z")), onTransition = (_, _) => throw new IllegalStateException("listener"))
    a[HttpTimeoutException] should be thrownBy cb.get(urlA)
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"
    }
  }

  it should "admit only ONE probe when the cooldown elapses, not every caller that arrives with it" in {
    // The class has always promised "one trial call", but the open check was a
    // plain read: once the window elapsed EVERY caller saw 0 remaining and went to
    // the wire together. Re-entering the breaker from inside the probe's own call
    // is the deterministic stand-in for that second queued thread.
    val (delegate, clock, cb) = breakerOpenedBy4Timeouts()
    clock.advanceSeconds(61) // cooldown elapsed

    var reentered: Option[Throwable] = None
    delegate.respond = _ => {
      if (reentered.isEmpty) reentered = Some(the[Throwable] thrownBy cb.get(urlA))
      "ok"
    }
    val callsBefore = delegate.calls
    thePoint {
      cb.get(urlA) shouldBe "ok"
      reentered.value shouldBe a[CircuitOpenException]
      delegate.calls shouldBe callsBefore + 1 // the second caller never reached the wire
    }
  }

  it should "say so every time a half-open probe re-opens it, not only the first time" in {
    // A block that outlives one cooldown used to log ONE "Circuit OPEN" line and
    // then nothing: `onFailure` re-armed the window silently whenever the breaker
    // was already open. Filmstarts' ~5min 429 blocks therefore read as 60s ones.
    val (said, _, clock, cb) = reportingBreaker()

    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    clock.advanceSeconds(61)
    a[HttpTimeoutException] should be thrownBy cb.get(urlA) // probe fails → re-open
    clock.advanceSeconds(121) // for twice the cooldown
    thePoint {
      a[HttpTimeoutException] should be thrownBy cb.get(urlA) // probe fails → re-open

      said.count(_.contains(hostA)) shouldBe 3
    }
  }

  // Ocine Gavarres (2026-10-29..11-12): one of its two A records is dead for everyone, so the host failed for hours on
  // end, and the breaker sent a probe every 60 s — each one three WARN lines (the failure, its retry, "STILL open"),
  // 2,480 in two weeks. A host whose probes keep failing is probed ever less often, doubling to a ceiling; one
  // success puts it straight back to the first cooldown.
  it should "back off its probes while they keep failing, up to a ceiling, and start over once the host answers" in {
    val delegate = new RequestLoggingHttpFetch(timeout)
    val clock    = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds,
      maxOpenDuration = 5.minutes, clock = clock)
    def openFor: Long = (the[CircuitOpenException] thrownBy cb.get(urlA)).openForMs / 1000

    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    val windows = (1 to 5).map { _ =>
      val window = openFor
      clock.advanceSeconds(window + 1)
      a[HttpTimeoutException] should be thrownBy cb.get(urlA) // the probe fails
      window
    }
    windows shouldBe Seq(60, 120, 240, 300, 300)

    clock.advanceSeconds(301)
    delegate.respond = _ => "ok"
    cb.get(urlA) shouldBe "ok"
    delegate.respond = _ => throw new HttpTimeoutException("request timed out")
    thePoint {
      (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      openFor shouldBe 60
    }
  }

  it should "announce the recovery too, so a blackout has an end in the log" in {
    val (said, delegate, clock, cb) = reportingBreaker()

    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    clock.advanceSeconds(61)
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"

      said.last should include ("CLOSED")
      said.last should include (hostA)
    }
  }

  it should "not announce a close for a host that was merely accruing failures" in {
    // Below the threshold nothing was ever announced, so the recovery isn't news
    // either — otherwise every transient blip pairs a silent failure with a
    // "CLOSED" line that has no "OPEN" to match.
    val said     = scala.collection.mutable.ListBuffer.empty[String]
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds,
      clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z")), report = Some(message => { said += message; () }))

    (1 to 3).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"

      said shouldBe empty
    }
  }

  it should "isolate hosts — one open breaker never blocks a healthy host" in {
    val delegate = new RequestLoggingHttpFetch(url => if (url.contains("helios")) throw new HttpTimeoutException("t") else "ok")
    val cb = breaker(delegate)
    thePoint {
      (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
      cb.openRemainingMillis(hostA) should be > 0L
      // Host A is open, but B is untouched and still served.
      cb.get(urlB) shouldBe "ok"
      a[CircuitOpenException] should be thrownBy cb.get(urlA)
    }
  }

  it should "close on a half-open probe that 404s — the host ANSWERED, so it is back" in {
    // `admit` re-arms the open window as it hands out the half-open probe, so a probe whose
    // outcome is recorded NOWHERE leaves the host blocked for another full cooldown. A 404
    // is not trip-worthy (the host replied), and it used to fall through both the success
    // and the failure branch — so the one reply that proves recovery bought another 60s of
    // fast-fail, and a host answering 404s could never be re-probed back to life.
    val clock = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb = breaker(delegate, clock)

    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA))
    cb.openRemainingMillis(hostA) should be > 0L

    clock.advanceSeconds(61)          // cooldown elapsed → this call is the probe
    delegate.respond = notFound
    a[HttpStatusException] should be thrownBy cb.get(urlA)

    withClue("a 404 from the probe means the host is serving again: ")(
      cb.openRemainingMillis(hostA) shouldBe 0L)
    // …and the very next call reaches the wire rather than fast-failing.
    delegate.respond = _ => "ok"
    thePoint {
      cb.get(urlA) shouldBe "ok"
    }
  }

  it should "do the same through getAsync: open, refuse without the wire, admit one re-armed probe, close when it 404s" in {
    val clock    = new MutableClock(Instant.parse("2026-06-23T00:00:00Z"))
    val delegate = new RequestLoggingHttpFetch(timeout)
    val cb       = breaker(delegate, clock)
    (1 to 4).foreach(_ => (the[java.util.concurrent.CompletionException] thrownBy cb.getAsync(urlA).join()).getCause shouldBe a[HttpTimeoutException])
    val refused = (the[java.util.concurrent.CompletionException] thrownBy cb.getAsync(urlA).join()).getCause
    refused shouldBe a[CircuitOpenException]
    refused.asInstanceOf[CircuitOpenException].openForMs shouldBe 60000L
    refused.asInstanceOf[CircuitOpenException].lastFailure shouldBe defined
    delegate.calls shouldBe 4

    clock.advanceSeconds(61) // cooldown elapsed: the next caller is the probe, and the window re-arms behind it
    var second: Option[Throwable] = None
    delegate.respond = url => {
      if (second.isEmpty) second = Some((the[java.util.concurrent.CompletionException] thrownBy cb.getAsync(urlA).join()).getCause)
      notFound(url)
    }
    (the[java.util.concurrent.CompletionException] thrownBy cb.getAsync(urlA).join()).getCause shouldBe a[HttpStatusException]
    second.value shouldBe a[CircuitOpenException]
    delegate.calls shouldBe 5
    withClue("the probe's 404 is the host answering: ")(cb.openRemainingMillis(hostA) shouldBe 0L)
    delegate.respond = _ => "ok"
    thePoint {
      cb.getAsync(urlA).join() shouldBe "ok"
    }
  }

  // A worker restarts on every deploy (62 in the week to 2026-11-16). With the breaker in memory alone each boot forgot
  // every host that was down: its circuit-open series ended until the host failed four more times, so one two-day
  // outage (kinoikar.mok-jar.pl's certificate) paged seven times. A breaker built over what the last one remembered
  // starts each such host half-open: still unrecovered, its first call the probe.
  "a breaker built after a restart" should "start a host the last one saw fail and never answer half-open" in {
    val memory   = new InMemoryUnrecoveredHosts
    val clock    = new MutableClock(Instant.parse("2026-11-12T13:50:00Z"))
    val before   = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), clock = clock, remembered = memory)
    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy before.get(urlA))
    memory.load().map(_.host) shouldBe Seq(hostA)
    memory.load().head.lastFailure.value should include("HttpTimeoutException")

    clock.advanceSeconds(180) // the deploy
    val wire  = new RequestLoggingHttpFetch(timeout)
    val after = new HostCircuitBreakerHttpFetch(wire, clock = clock, remembered = memory)
    after.unrecoveredHosts shouldBe Seq(hostA)          // the outage's series carries on through the boot
    a[HttpTimeoutException] should be thrownBy after.get(urlA)
    wire.calls shouldBe 1                                // one probe, not four fresh failures
    a[CircuitOpenException] should be thrownBy after.get(urlA)
    after.unrecoveredHosts shouldBe Seq(hostA)

    clock.advanceSeconds(121)
    wire.respond = _ => "ok"
    thePoint {
      after.get(urlA) shouldBe "ok"
      after.unrecoveredHosts shouldBe empty
      memory.load() shouldBe empty                         // answered: the next boot starts it closed
    }
  }

  it should "let go of a host nothing has seen fail for longer than it remembers" in {
    val memory = new InMemoryUnrecoveredHosts
    val clock  = new MutableClock(Instant.parse("2026-11-12T13:50:00Z"))
    memory.failed(UnrecoveredHosts.Host(hostA, Some("SSLHandshakeException"),
      clock.instant().minusMillis(HostCircuitBreakerHttpFetch.RememberFor.toMillis + 1000)))
    val cb = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(), clock = clock, remembered = memory)
    thePoint {
      cb.unrecoveredHosts shouldBe empty
      memory.load() shouldBe empty
    }
  }

  it should "start with no host down when what it remembers cannot be read" in {
    val unreadable = new UnrecoveredHosts {
      def load(): Seq[UnrecoveredHosts.Host]          = throw new IllegalStateException("no database")
      def failed(host: UnrecoveredHosts.Host): Unit   = throw new IllegalStateException("no database")
      def recovered(host: String): Unit               = ()
    }
    val cb = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), failureThreshold = 4,
      clock = new MutableClock(Instant.parse("2026-11-12T13:50:00Z")), remembered = unreadable)
    thePoint {
      cb.unrecoveredHosts shouldBe empty
      (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get(urlA)) // a failed write is not the request's
      cb.unrecoveredHosts shouldBe Seq(hostA)
    }
  }
}
