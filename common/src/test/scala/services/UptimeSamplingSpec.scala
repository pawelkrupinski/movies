package services

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.{BytesByUrlHttpFetch, ConstantHttpFetch}
import tools.{ForwardingHttpFetch, HttpFetch, HttpStatusException, HttpTelemetry, RequestLoggingHttpFetch}

import java.io.IOException
import java.net.ConnectException
import tools.ThePoint.thePoint

class UptimeSamplingSpec extends AnyFlatSpec with Matchers {

  // Cinema-host suppression is INJECTED now (the worker derives it from
  // CinemaScraperCatalog.scrapeHosts), not hardcoded. Tests that exercise
  // suppression pass the set explicitly; the rest use the empty default.
  private def fixture(cinemaHosts: Set[String] = Set.empty) = {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val delegate = new RequestLoggingHttpFetch(_ => "ok")
    val fetch = new HttpTelemetry(delegate, new UptimeSampling(monitor, Unclocked, cinemaHosts))
    (fetch, delegate, monitor)
  }

  /** A stopwatch that never moves: these specs read what is booked, not how long it took. */
  private val Unclocked = new tools.Stopwatch(() => 0L)

  private def samplingFor(cinemaHosts: Set[String] = Set.empty) =
    new UptimeSampling(new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ()), Unclocked, cinemaHosts)

  private def isFailure(e: Throwable): Boolean = UptimeSampling.sampleOf(e) == UptimeSampling.Sample.Down

  // A call its caller interrupted (an overrun scrape cut by AdaptiveTimeoutScraper) never got an answer, so it is
  // neither the service working nor failing; it used to count as a success and paint the bar green.
  "a call its caller interrupted" should "record nothing for the service, sync or async" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new InterruptedException()
    thePoint {
      an[InterruptedException] should be thrownBy fetch.get("https://api.themoviedb.org/3/movie/1")
      an[Exception] should be thrownBy fetch.getAsync("https://api.themoviedb.org/3/movie/2").join()
      monitor.history("TMDB").map(bucket => bucket.successes + bucket.failures).sum shouldBe 0
    }
  }

  "classify" should "map TMDB domain to TMDB" in {
    val sampling = samplingFor()
    thePoint {
      sampling.classify("https://api.themoviedb.org/3/search/movie?query=test") shouldBe Some("TMDB")
    }
  }

  it should "map IMDb domains to IMDb" in {
    val sampling = samplingFor()
    thePoint {
      sampling.classify("https://caching.graphql.imdb.com/graphql") shouldBe Some("IMDb")
      sampling.classify("https://v3.sg.media-imdb.com/suggestion/a/test.json") shouldBe Some("IMDb")
    }
  }

  it should "map Filmweb to Filmweb" in {
    val sampling = samplingFor()
    thePoint {
      sampling.classify("https://www.filmweb.pl/api/v1/film/123") shouldBe Some("Filmweb")
    }
  }

  // 2026-12-09: a URL naming no host (`file:`, a bare path) classified as Some(null) -- an uptime row with no name.
  it should "classify a URL naming no host, or no URL at all, as nothing" in {
    val sampling = samplingFor()
    thePoint {
      sampling.classify("file:///tmp/x") shouldBe None
      sampling.classify("not a url") shouldBe None
    }
  }

  it should "suppress hosts in the injected cinema-host set" in {
    val sampling = samplingFor(Set("www.multikino.pl", "restapi.helios.pl", "kinomuranow.pl"))
    thePoint {
      sampling.classify("https://www.multikino.pl/api/repertoire") shouldBe None
      sampling.classify("https://restapi.helios.pl/api/showtimes") shouldBe None
      sampling.classify("https://kinomuranow.pl/repertuar/") shouldBe None
    }
  }

  it should "record a cinema host that is NOT in the suppressed set (default empty)" in {
    // Suppression is opt-in via the injected set; without it the host is a
    // plain catch-all row. This is what makes a NEW cinema leak into "Other"
    // until its scraper declares the host — the bug this change fixes upstream.
    val sampling = samplingFor()
    thePoint {
      sampling.classify("https://kinomuranow.pl/repertuar/") shouldBe Some("kinomuranow.pl")
    }
  }

  it should "let a named enrichment row win over cinema-host suppression" in {
    // filmweb.pl is both scraped (FilmwebShowtimesClient) and read for ratings;
    // its enrichment health is what the page wants, so enrichment beats suppress.
    val sampling = samplingFor(Set("www.filmweb.pl"))
    thePoint {
      sampling.classify("https://www.filmweb.pl/api/v1/cinema/2305/seances") shouldBe Some("Filmweb")
    }
  }

  it should "use raw hostname for unknown domains" in {
    val sampling = samplingFor()
    thePoint {
      sampling.classify("https://api.example.com/test") shouldBe Some("api.example.com")
    }
  }

  it should "force the by-name cinemaHosts thunk only once across many calls" in {
    var evaluations = 0
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val sampling = new UptimeSampling(monitor, Unclocked, {
      evaluations += 1; Set("kinomuranow.pl")
    })
    sampling.classify("https://kinomuranow.pl/a")
    sampling.classify("https://kinomuranow.pl/b")
    sampling.classify("https://api.example.com/c")
    thePoint {
      evaluations shouldBe 1
    }
  }

  "isFailure" should "classify IOException as failure" in {
    thePoint {
      isFailure(new IOException("Connection refused")) shouldBe true
    }
  }

  it should "classify ConnectException as failure" in {
    thePoint {
      isFailure(new ConnectException("Connection refused")) shouldBe true
    }
  }

  it should "classify HTTP 5xx as failure" in {
    thePoint {
      isFailure(new RuntimeException("HTTP 503 for GET https://example.com")) shouldBe true
    }
  }

  // A soft-block / rate-limit is a REAL outage the enrichment sources hit
  // (Filmweb / Multikino behind Cloudflare, blocking the Fly datacenter IP).
  // Before this it read as a success, so a blocked source rendered green on
  // /uptime — the whole reason a Filmweb block stayed invisible for days.
  it should "classify HTTP 403 (soft-block) as failure" in {
    thePoint {
      isFailure(new HttpStatusException(403, "GET", "https://www.filmweb.pl/x", None)) shouldBe true
    }
  }

  it should "classify HTTP 429 (rate-limited) as failure" in {
    thePoint {
      isFailure(new HttpStatusException(429, "GET", "https://www.filmweb.pl/x", None)) shouldBe true
    }
  }

  it should "not classify HTTP 404 as failure (probe not-found signal)" in {
    // Both the typed exception and the bare-message form MC/RT probes throw.
    thePoint {
      isFailure(new HttpStatusException(404, "GET", "https://www.metacritic.com/x", None)) shouldBe false
      isFailure(new RuntimeException("HTTP 404 for GET https://example.com")) shouldBe false
    }
  }

  "get" should "record success for enrichment service calls" in {
    val (fetch, _, monitor) = fixture()
    fetch.get("https://api.themoviedb.org/3/search/movie?query=test")
    thePoint {
      monitor.history("TMDB").head.successes shouldBe 1
      monitor.history("TMDB").head.failures shouldBe 0
    }
  }

  it should "record failure with error message on connection error" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new IOException("Connection refused")
    intercept[IOException] { fetch.get("https://api.themoviedb.org/3/search") }
    val bucket = monitor.history("TMDB").head
    thePoint {
      bucket.failures shouldBe 1
      bucket.errors.head should include ("Connection refused")
    }
  }

  it should "record success on HTTP 404 (service reachable)" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new RuntimeException("HTTP 404 for GET https://api.themoviedb.org/x")
    thePoint {
      intercept[RuntimeException] { fetch.get("https://api.themoviedb.org/x") }
      monitor.history("TMDB").head.successes shouldBe 1
      monitor.history("TMDB").head.failures shouldBe 0
      monitor.history("TMDB").head.errors shouldBe empty
    }
  }

  it should "record failure with error message on HTTP 503" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new RuntimeException("HTTP 503 for GET https://www.filmweb.pl/x")
    intercept[RuntimeException] { fetch.get("https://www.filmweb.pl/x") }
    val bucket = monitor.history("Filmweb").head
    thePoint {
      bucket.failures shouldBe 1
      bucket.errors.head should include ("HTTP 503")
    }
  }

  // End-to-end: a Filmweb 403 soft-block must record a FAILURE (visible on
  // /uptime), not a success. This is the gap that hid a datacenter-IP block —
  // the uptime telemetry sees the throw before FilmwebClient's Try swallows it.
  it should "record a FAILURE on an HTTP 403 soft-block (so it shows on /uptime)" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new HttpStatusException(403, "GET", "https://www.filmweb.pl/x", None)
    intercept[HttpStatusException] { fetch.get("https://www.filmweb.pl/x") }
    val bucket = monitor.history("Filmweb").head
    thePoint {
      bucket.failures shouldBe 1
      bucket.successes shouldBe 0
      bucket.errors.head should include ("HTTP 403")
    }
  }

  it should "not record calls to a suppressed cinema host" in {
    val (fetch, _, monitor) = fixture(Set("www.multikino.pl"))
    fetch.get("https://www.multikino.pl/api/repertoire")
    thePoint {
      monitor.services shouldBe empty
    }
  }

  // The charset-mojibake regression: a legacy single-byte site (Kino Pod
  // Baranami / Charlie serve raw ISO-8859-2 with no charset declaration) is
  // fetched through the uptime telemetry over RealHttpFetch in prod. The client calls
  // `getBytes` to decode with the right charset. If the wrapper inherits the
  // lossy base default (`get(url).getBytes(UTF_8)`), the wire bytes get
  // UTF-8-decoded → re-encoded → "ż" becomes "ďż˝". getBytes MUST pass the
  // delegate's RAW bytes straight through.
  "getAsync" should "record a reply and a 404 as up and a failure as down, as get does" in {
    val (fetch, delegate, monitor) = fixture()
    fetch.getAsync("https://api.themoviedb.org/3/movie/1").join() shouldBe "ok"
    delegate.respond = _ => throw new HttpStatusException(404, "GET", "https://api.themoviedb.org/x", None)
    an[Exception] should be thrownBy fetch.getAsync("https://api.themoviedb.org/x").join()
    delegate.respond = _ => throw new IOException("Connection refused")
    an[Exception] should be thrownBy fetch.getAsync("https://api.themoviedb.org/y").join()
    val bucket = monitor.history("TMDB").head
    thePoint {
      bucket.successes shouldBe 2
      bucket.failures shouldBe 1
      bucket.errors.head should include ("Connection refused")
    }
  }

  "getBytes" should "pass the delegate's raw wire bytes through, not re-encode via get" in {
    // "Dzień" in ISO-8859-2 (ń = 0xF1) — a UTF-8 decode of these bytes is lossy.
    val rawIso88592 = Array[Byte](0x44, 0x7A, 0x69, 0x65, 0xF1.toByte)
    val monitor  = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val delegate = new BytesByUrlHttpFetch(_ => rawIso88592)  // its `get` decodes UTF-8, which loses the byte if re-encoded
    val fetch = new HttpTelemetry(delegate, new UptimeSampling(monitor, Unclocked))
    thePoint {
      fetch.getBytes("https://bilety.example.pl/repertuar") shouldBe rawIso88592
    }
  }

  it should "record getBytes outcomes on the monitor like get does" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new IOException("Connection refused")
    thePoint {
      intercept[IOException] { fetch.getBytes("https://api.themoviedb.org/3/x") }
      monitor.history("TMDB").head.failures shouldBe 1
    }
  }

  // An async failure is read out of the wrapper a future reports it in, as the outcome counter always read it.
  "getAsync" should "read a failure out of its CompletionException or ExecutionException" in {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val delegate = new ForwardingHttpFetch {
      private val leaf = new ConstantHttpFetch("ok")
      override protected def around[T](url: String)(call: HttpFetch => T): T = call(leaf)
      override protected def next(url: String): HttpFetch = leaf
      override def getAsync(url: String): java.util.concurrent.CompletableFuture[String] =
        java.util.concurrent.CompletableFuture.failedFuture(
          if (url.endsWith("e")) new java.util.concurrent.ExecutionException(new IOException("reset"))
          else new java.util.concurrent.CompletionException(new IOException("reset")))
    }
    val fetch = new HttpTelemetry(delegate, new UptimeSampling(monitor, Unclocked))
    thePoint {
      an[Exception] should be thrownBy fetch.getAsync("https://api.themoviedb.org/e").join()
      an[Exception] should be thrownBy fetch.getAsync("https://api.themoviedb.org/c").join()
      monitor.history("TMDB").head.failures shouldBe 2
    }
  }

  // A fatal error ends a call the page has nothing to say on, sync or async.
  it should "take no sample of a call that died of an Error" in {
    val (fetch, delegate, monitor) = fixture()
    delegate.respond = _ => throw new AssertionError("boom")
    thePoint {
      an[AssertionError] should be thrownBy fetch.get("https://api.themoviedb.org/1")
      monitor.services shouldBe empty
      UptimeSampling.sampleOf(new AssertionError("boom")) shouldBe UptimeSampling.Sample.Unsampled
    }
  }
}
