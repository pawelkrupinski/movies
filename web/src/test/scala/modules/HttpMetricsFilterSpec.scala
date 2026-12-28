package modules

import tools.SpecTimeouts

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.Materializer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.streams.Accumulator
import play.api.mvc.{EssentialAction, Headers, RequestHeader, Result, Results}
import play.api.routing.{HandlerDef, Router}
import play.api.test.FakeRequest
import services.metrics.PrometheusExposition
import services.metrics.web.{WebHttpMetrics, WebRouteUsageMetrics}

import scala.concurrent.{Await, ExecutionContext, Future}

/**
 * Locks the request metrics the web tier publishes on its own `/metrics`
 * (`kinowo_web_http_requests_total`, `kinowo_web_http_request_duration_seconds`)
 * — the replacement for the dead `fly_app_http_*` proxy series.
 *
 * The load-bearing assertion is the CARDINALITY one: a per-film request must
 * label with the route PATTERN (`/:city/movie/:slug`), never the raw URI. Getting
 * that wrong doesn't fail anything visible — the panels still draw — it just
 * mints one permanent series per film slug per city until the 4 GB monitoring
 * box falls over weeks later. So it is asserted two ways: the slug must not
 * appear anywhere in the exposition, and two DIFFERENT films must collapse onto
 * one series rather than two.
 *
 * Route-path strings below are copied verbatim from the generated
 * `router.Routes` (`this.prefix + "$" + "city<[^/]+>/movie/" + ...`), so the
 * normalisation is exercised against Play's real spelling rather than a
 * convenient one.
 */
class HttpMetricsFilterSpec extends AnyFlatSpec with Matchers {

  private val sys: ActorSystem = ActorSystem("http-metrics-filter-spec")
  private val mat: Materializer = Materializer(sys)
  private given Materializer = mat
  private val executionContext: ExecutionContext = sys.dispatcher
  private given ExecutionContext = executionContext

  private val Counter   = "kinowo_web_http_requests_total"
  private val Histogram = "kinowo_web_http_request_duration_seconds"
  private val Bytes     = "kinowo_web_http_response_bytes"

  // Exactly what the router generates for `GET /:city/movie/:slug`.
  private val FilmBySlugPath = "/$city<[^/]+>/movie/$slug<[^/]+>"
  private val CityIndexPath  = "/$city<[^/]+>/"
  private val MetricsPath    = "/metrics"

  /** A fresh registry + filter per scenario — a Prometheus metric name may be
   *  registered only once per registry, and counters never reset, so sharing one
   *  would make every assertion depend on test order.
   *
   *  The stopwatch's clock is a fixed 250 ms step so the histogram lands in a known bucket
   *  and the duration assertions can't flake on a slow machine. */
  private class Harness(elapsedNanos: Long = 250_000_000L) {
    private val registry = new PrometheusRegistry()
    private val metrics  = new WebHttpMetrics(registry, country = "pl")
    private var ticks    = 0L
    private val usage    = new WebRouteUsageMetrics(registry, "pl", new tools.MutableClock(java.time.Instant.parse("2026-10-11T12:00:00Z")))
    private val filter   = new HttpMetricsFilter(metrics, usage, new tools.Stopwatch(() => { ticks += elapsedNanos; ticks }))

    def run(request: RequestHeader, upstream: Result = Results.Ok("ok")): Result = {
      val action = EssentialAction(_ => Accumulator.done(upstream))
      Await.result(filter(action)(request).run(), SpecTimeouts.Io)
    }

    /** Runs a handler whose future FAILS, the way an unhandled controller
     *  exception reaches the filter chain (Play's error handler is outside it). */
    def runFailing(request: RequestHeader, error: Throwable): Unit = {
      val action = EssentialAction(_ => Accumulator.done(Future.failed[Result](error)))
      Await.ready(filter(action)(request).run(), SpecTimeouts.Io)
    }

    def exposition: String = PrometheusExposition.render(registry)

    /** The value on the exposition line whose `name{labels}` matches exactly. */
    def valueOf(series: String): Option[Double] =
      exposition.linesIterator
        .find(_.startsWith(series + " "))
        .map(_.substring(series.length).trim.toDouble)

    def counterLines: Seq[String] =
      exposition.linesIterator.filter(_.startsWith(Counter + "{")).toSeq

    /** The series of `family` that counted something: a counter's lines, a histogram's `_count` lines, above 0. The
     *  histograms carry a series from construction (seeded at 0, deploy.WebMetricsAtBootSpec), so a family's mere
     *  presence says nothing about a request. */
    def recorded(family: String): Seq[String] =
      exposition.linesIterator
        .filter(line => line.startsWith(family + "{") || line.startsWith(family + "_count{"))
        .filter(_.split(' ').last.toDouble > 0).toSeq
  }

  private def routed(method: String, uri: String, routePath: String,
    controller: String = "controllers.MovieController", action: String = "index"): RequestHeader =
    FakeRequest(method, uri).addAttr(
      Router.Attrs.HandlerDef,
      HandlerDef(getClass.getClassLoader, "router", controller, action,
        Seq(classOf[String]), method, routePath, "", Seq.empty))

  // ── 1. It records at all ──────────────────────────────────────────────────

  "HttpMetricsFilter" should "increment the request counter and observe the latency histogram" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/", CityIndexPath))

    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="2xx"}""") shouldBe Some(1.0)
    harness.valueOf(s"""${Histogram}_count{country="pl",method="GET",route="/:city/"}""") shouldBe Some(1.0)
    // 250 ms of injected clock, so the sum is the real observation, not a zero
    // that a broken `observe` would also produce.
    harness.valueOf(s"""${Histogram}_sum{country="pl",method="GET",route="/:city/"}""") shouldBe Some(0.25)
    // …and it landed in the 0.25s bucket, i.e. the buckets actually bracket a
    // page-render workload rather than saturating at the first boundary.
    harness.valueOf(s"""${Histogram}_bucket{country="pl",method="GET",route="/:city/",le="0.25"}""") shouldBe Some(1.0)
    harness.valueOf(s"""${Histogram}_bucket{country="pl",method="GET",route="/:city/",le="0.15"}""") shouldBe Some(0.0)
  }

  it should "pass the upstream result through untouched" in {
    val harness = new Harness()
    val result  = harness.run(routed("GET", "/poznan/", CityIndexPath), Results.Created("made"))
    result.header.status shouldBe 201
    Await.result(result.body.consumeData, SpecTimeouts.Io).utf8String shouldBe "made"
  }

  // ── 2. Cardinality: the route PATTERN, never the raw URI ──────────────────

  it should "label a parameterised route with its pattern, not the requested URI" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/movie/interstellar-2014", FilmBySlugPath, action = "filmBySlug"))

    harness.valueOf(
      s"""$Counter{country="pl",method="GET",route="/:city/movie/:slug",status="2xx"}""") shouldBe Some(1.0)
    // The whole point: no user- or corpus-derived token reaches a label value.
    harness.exposition should not include "interstellar-2014"
    harness.exposition should not include "poznan"
  }

  it should "collapse different films and cities onto ONE series" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/movie/interstellar-2014", FilmBySlugPath, action = "filmBySlug"))
    harness.run(routed("GET", "/wroclaw/movie/diuna-2021", FilmBySlugPath, action = "filmBySlug"))
    harness.run(routed("GET", "/warszawa/movie/pulp-fiction-1994", FilmBySlugPath, action = "filmBySlug"))

    withClue(s"expected one series, got:\n${harness.counterLines.mkString("\n")}\n") {
      harness.counterLines should have size 1
    }
    harness.valueOf(
      s"""$Counter{country="pl",method="GET",route="/:city/movie/:slug",status="2xx"}""") shouldBe Some(3.0)
  }

  it should "bucket an unrouted request as `other` rather than minting a series per probed path" in {
    val harness = new Harness()
    // No HandlerDef: nothing matched, which is what a scanner's 404 looks like.
    harness.run(FakeRequest("GET", "/wp-admin/setup-config.php"), Results.NotFound)
    harness.run(FakeRequest("GET", "/.env"), Results.NotFound)

    harness.counterLines should have size 1
    harness.valueOf(s"""$Counter{country="pl",method="GET",route="other",status="4xx"}""") shouldBe Some(2.0)
    harness.exposition should not include "wp-admin"
  }

  it should "clamp an unknown request method, which is client-controlled" in {
    val harness = new Harness()
    harness.run(FakeRequest("BREW", "/nope"), Results.NotFound)

    harness.valueOf(s"""$Counter{country="pl",method="other",route="other",status="4xx"}""") shouldBe Some(1.0)
    harness.exposition should not include "BREW"
  }

  // ── 3. The scrape must not measure itself ─────────────────────────────────

  it should "not count the /metrics endpoint itself" in {
    val harness = new Harness()
    harness.run(routed("GET", "/metrics", MetricsPath, "controllers.MetricsController", "metrics"))

    harness.recorded(Counter) shouldBe empty
    harness.recorded(Histogram) shouldBe empty
  }

  it should "not count /metrics even when the request arrives without a matched route" in {
    val harness = new Harness()
    harness.run(FakeRequest("GET", "/metrics"))

    harness.recorded(Counter) shouldBe empty
  }

  it should "not count the synthetic probe, which monitoring-1 fires at the biggest pages every minute" in {
    val harness = new Harness()
    harness.run(routed("GET", "/us/new-york/", CityIndexPath)
      .withHeaders(Headers("User-Agent" -> "kinowo-synthetic-probe/1 (+https://kinowo.net)")),
      Results.Ok("x" * 4096).withHeaders("Content-Length" -> "4096"))

    harness.recorded(Counter) shouldBe empty
    harness.recorded(Histogram) shouldBe empty
    harness.recorded(Bytes) shouldBe empty
  }

  it should "leave out the User-Agent the probes are ACTUALLY configured with, not just a copy of it" in {
    // The two ends of this contract live in different languages: the probe's
    // User-Agent is a NixOS option default, the prefix is here. A rename on the
    // nix side alone would put the probe back into the visitor metrics -- and
    // over the traffic floor of WebPageTooHeavy and WebPageLatencyHigh, which is
    // what it did from 2026-09-24 -- with every other test still green.
    val relative = "infra/nix/modules/roles/synthetic-probes.nix"
    val nix = Iterator
      .iterate(new java.io.File(".").getAbsoluteFile)(_.getParentFile)
      .takeWhile(_ != null)
      .map(dir => new java.io.File(dir, relative))
      .find(_.isFile)
      .getOrElse(fail(s"no $relative in any parent directory"))
    val source = scala.io.Source.fromFile(nix)(using scala.io.Codec.UTF8)
    val text = try source.mkString finally source.close()
    val configured = """(?s)userAgent\s*=\s*lib\.mkOption\s*\{.*?default\s*=\s*"([^"]+)"""".r
      .findFirstMatchIn(text).map(_.group(1))
      .getOrElse(fail(s"no userAgent default in $relative"))

    val harness = new Harness()
    harness.run(routed("GET", "/uk/london/", CityIndexPath).withHeaders(Headers("User-Agent" -> configured)))
    withClue(s"$relative sends User-Agent '$configured': ") {
      harness.recorded(Counter) shouldBe empty
    }
  }

  it should "not count the kubelet's /health and /ready probes, which reach the root overlay unrouted" in {
    // `AppLoader.rootOperationalRoutes` answers them through `Router.from`, which attaches no HandlerDef:
    // counted, every pod's startup/readiness/liveness probes were the bulk of the `other` route.
    val harness = new Harness()
    harness.run(FakeRequest("GET", "/health"))
    harness.run(FakeRequest("GET", "/ready"), Results.ServiceUnavailable)

    harness.recorded(Counter) shouldBe empty
    harness.recorded(Histogram) shouldBe empty
    harness.exposition should not include "kinowo_web_route_last_called_seconds{"
  }

  it should "not count the iOS app running in a Simulator: our own CI's XCUITest runs" in {
    // `KinowoUserAgent` (ios/Kinowo/Networking) adds `; Simulator` to a Simulator build's User-Agent.
    val harness = new Harness()
    harness.run(routed("GET", "/warszawa/", CityIndexPath)
      .withHeaders(Headers("User-Agent" -> "KinowoIOS/2.0.20 (iOS 26.5; Simulator)")))

    harness.recorded(Counter) shouldBe empty
    harness.exposition should not include "kinowo_web_route_last_called_seconds{"
  }

  it should "still count the iOS app on a real device" in {
    val harness = new Harness()
    harness.run(routed("GET", "/warszawa/", CityIndexPath).withHeaders(Headers("User-Agent" -> "KinowoIOS/2.0.20 (iOS 26.5)")))

    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="2xx"}""") shouldBe Some(1.0)
  }

  it should "still count a visitor whose User-Agent merely mentions kinowo" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/", CityIndexPath).withHeaders(Headers("User-Agent" -> "KinowoIOS/2.0.9")))

    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="2xx"}""") shouldBe Some(1.0)
  }

  // ── 4. Status classes ─────────────────────────────────────────────────────

  it should "record the status class rather than the code" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/", CityIndexPath), Results.Redirect("/poznan/", 301))
    harness.run(routed("GET", "/poznan/", CityIndexPath), Results.NotModified)
    harness.run(routed("GET", "/poznan/", CityIndexPath), Results.InternalServerError("boom"))

    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="3xx"}""") shouldBe Some(2.0)
    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="5xx"}""") shouldBe Some(1.0)
    // 301 and 304 share a series — the documented cost of the class label.
    harness.counterLines should have size 2
  }

  it should "count a handler that throws as a 5xx" in {
    val harness = new Harness()
    harness.runFailing(routed("GET", "/poznan/", CityIndexPath), new RuntimeException("kaboom"))

    // Play's error handler renders the 500 outside the filter chain, so without
    // an explicit failure branch the app's own 500s would be the only responses
    // never counted.
    harness.valueOf(s"""$Counter{country="pl",method="GET",route="/:city/",status="5xx"}""") shouldBe Some(1.0)
    harness.valueOf(s"""${Histogram}_count{country="pl",method="GET",route="/:city/"}""") shouldBe Some(1.0)
  }

  // ── RESPONSE SIZE ────────────────────────────────────────────────────────────
  //
  // The metric exists because SIZE AND LATENCY DO NOT MOVE TOGETHER. Measured on
  // 2026-09-04: `/us/los-angeles/movies` produced its response header in ~50 ms
  // and then handed the visitor 1.66 MB gzipped (70,209 showtimes), so every
  // latency percentile read healthy while the page took seconds to arrive on a
  // real connection. London 1.27 MB, New York 1.31 MB, Chicago 1.17 MB, against
  // ~200 KB for a typical city. Nothing in Prometheus could see any of it.

  it should "record the response size a request actually put on the wire" in {
    val h = new Harness()
    h.run(routed("GET", "/london/movies", CityIndexPath),
          Results.Ok("x" * 300000).withHeaders("Content-Length" -> "300000"))
    // 300 KB lands above the 262144 bound and at or below 524288.
    h.valueOf(Bytes + s"""_bucket{country="pl",method="GET",route="/:city/",le="262144.0"}""") shouldBe Some(0.0)
    h.valueOf(Bytes + s"""_bucket{country="pl",method="GET",route="/:city/",le="524288.0"}""") shouldBe Some(1.0)
    h.valueOf(Bytes + s"""_sum{country="pl",method="GET",route="/:city/"}""") shouldBe Some(300000.0)
  }

  it should "measure the COMPRESSED size, because the filter sits outside gzip" in {
    // The result reaching this filter has already been through the gzip filter,
    // so its Content-Length is the compressed body. A 1.6 MB gzipped listing
    // must record as 1.6 MB, not as the ~20 MB of HTML that produced it.
    val h = new Harness()
    h.run(routed("GET", "/los-angeles/movies", CityIndexPath),
          Results.Ok("gz").withHeaders("Content-Length" -> "1657425"))
    h.valueOf(Bytes + s"""_sum{country="pl",method="GET",route="/:city/"}""") shouldBe Some(1657425.0)
    h.valueOf(Bytes + s"""_bucket{country="pl",method="GET",route="/:city/",le="1048576.0"}""") shouldBe Some(0.0)
    h.valueOf(Bytes + s"""_bucket{country="pl",method="GET",route="/:city/",le="2097152.0"}""") shouldBe Some(1.0)
  }

  it should "record NO size for a streamed body, rather than a misleading zero" in {
    // The SSE streams (`/uptime/stream`) have no Content-Length. Observing 0 for
    // them would drag every percentile down and make the metric say the opposite
    // of the truth, so they are absent from the histogram entirely.
    val h = new Harness()
    h.run(routed("GET", "/uptime/stream", CityIndexPath),
          Results.Ok.chunked(org.apache.pekko.stream.scaladsl.Source.single(
            org.apache.pekko.util.ByteString("event: tick"))))
    h.valueOf(Bytes + s"""_count{country="pl",method="GET",route="/:city/"}""") shouldBe None
    // ...while the request itself is still counted and timed.
    h.valueOf(Histogram + s"""_count{country="pl",method="GET",route="/:city/"}""") shouldBe Some(1.0)
  }

  // ── Route usage: the retirement signal ────────────────────────────────────

  it should "stamp when the route was last called, by client kind" in {
    val harness = new Harness()
    harness.run(routed("GET", "/poznan/", CityIndexPath).withHeaders(Headers("User-Agent" -> "KinowoAndroid/2.1.3 (Android 15; API 35)")))

    harness.valueOf(s"""kinowo_web_route_last_called_seconds{client="android_app",country="pl",route="/:city/"}""") shouldBe
      Some(java.time.Instant.parse("2026-10-11T12:00:00Z").getEpochSecond.toDouble)
  }

  it should "not stamp route usage for the /metrics scrape" in {
    val harness = new Harness()
    harness.run(routed("GET", MetricsPath, MetricsPath))
    harness.exposition should not include "kinowo_web_route_last_called_seconds{"
  }
}
