package tools

import java.io.{FileNotFoundException, IOException}
import java.net.ConnectException
import java.net.http.HttpTimeoutException
import java.util.concurrent.{CancellationException, CompletableFuture, CompletionException, ExecutionException}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.{ListingThinness, MonitoringHttpFetch, UptimeRecorder, UptimeSampling}
import services.metrics.worker.WorkerHttpMetrics

/** The worker's two meters, `MonitoringHttpFetch` over the chain and `CountingHttpFetch` over the leaf (as
 *  `HttpWiring.phaseFetch` stacked them), against one [[HttpTelemetry]] decorator with each sink at the same place:
 *  for the same requests, every member and every failure, the real `kinowo_worker_http` / `kinowo_worker_source_http`
 *  series (names, labels, values), the uptime calls and the counter's log lines must be identical. Dropped once the
 *  proof has run, as the frozen readers before it were. */
class HttpTelemetryEquivalenceSpec extends AnyFlatSpec with Matchers {

  /** Every uptime call, as the page would book it (a success's time aside: it is a stopwatch's). */
  private final class RecordingUptime extends UptimeRecorder {
    val calls = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    def recordSuccess(service: String): Unit = { calls.add(s"success $service"); () }
    def recordSuccess(service: String, durationMs: Long, thin: ListingThinness): Unit = { calls.add(s"success $service $thin"); () }
    def recordFallbackSuccess(service: String, durationMs: Long, thin: ListingThinness): Unit = { calls.add(s"fallback $service"); () }
    def recordEmpty(service: String, durationMs: Long): Unit = { calls.add(s"empty $service"); () }
    def recordFailure(service: String, error: String): Unit = { calls.add(s"failure $service $error"); () }
    def tagService(service: String, tags: Set[String]): Boolean = false
  }

  /** The leaf: answers `url` per `outcome`, its async side completing at once on the caller's thread. */
  private final class Leaf(outcome: Outcome) extends HttpFetch {
    val notes = mutable.ListBuffer.empty[String]
    override def get(url: String): String = outcome.sync()
    override def post(url: String, body: String, contentType: String): String = outcome.sync()
    override def getAsync(url: String): CompletableFuture[String] = outcome.async()
    override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit = { notes += url; () }
  }

  private final case class Outcome(name: String, sync: () => String, async: () => CompletableFuture[String])

  private def answering: Outcome = Outcome("a reply", () => "body", () => CompletableFuture.completedFuture("body"))
  private def failing(failure: => Throwable): Outcome =
    Outcome(s"$failure", () => throw failure, () => CompletableFuture.failedFuture(failure))
  /** A failure reported through a dependent stage: the future wraps it in a `CompletionException`. */
  private def failingDownstream(failure: => Throwable): Outcome =
    Outcome(s"$failure downstream", () => throw failure,
      () => CompletableFuture.failedFuture[String](failure).thenApply(identity))

  private val failures: Seq[() => Throwable] = Seq(
    () => new HttpStatusException(404, "GET", "u", None), () => new HttpStatusException(403, "GET", "u", None),
    () => new HttpStatusException(410, "GET", "u", None), () => new HttpStatusException(429, "GET", "u", None),
    () => new HttpStatusException(503, "GET", "u", Some(scala.concurrent.duration.Duration(5, "s"))),
    () => new HttpStatusException(500, "GET", "u", None), () => new HttpStatusException(502, "GET", "u", None),
    () => new HttpStatusException(422, "GET", "u", None), () => new HttpStatusException(301, "GET", "u", None),
    () => new HttpTimeoutException("timed out"), () => new ConnectException("refused"), () => new IOException("reset"),
    () => new FileNotFoundException("no fixture"), () => new CircuitOpenException("api.themoviedb.org", 10L),
    () => new InterruptedException("stop"), () => new CancellationException("cancelled"),
    () => new UnexpectedBodyException("https://x", "not JSON", "<html>"), () => new RuntimeException("HTTP 503 for GET x"),
    () => new RuntimeException("HTTP 404 for GET x"), () => new EgressProviderException(429, "Zyte http=429 for x"),
    () => new IllegalStateException("weird"), () => new CompletionException(new IOException("wrapped")))

  private val outcomes: Seq[Outcome] =
    answering +: (failures.map(f => failing(f())) ++ failures.map(f => failingDownstream(f())))

  private val urls = Seq("https://api.themoviedb.org/3/movie/1?api_key=k", "https://www.filmweb.pl/film/x",
    "https://kino.example/repertuar", "https://other.example/x", "not a url")

  private val CinemaHosts = Set("kino.example")

  /** What one side's meters saw: every series of both counters, the uptime calls, the counter's log lines (by its
   *  logger), the notes reaching the leaf, and what each call returned or threw. */
  private def observe(phase: String, outcome: Outcome, loggerName: String,
                      chain: (Leaf, HttpOutcomeRecorder, UptimeRecorder) => HttpFetch): Seq[String] = {
    val registry = new PrometheusRegistry()
    val metrics  = new WorkerHttpMetrics(Seq("pl"), registry)
    val uptime   = new RecordingUptime
    val leaf     = new Leaf(outcome)
    val fetch    = chain(leaf, metrics.recorderFor("pl", phase, CinemaHosts), uptime)
    val results  = mutable.ListBuffer.empty[String]
    def attempt(what: String)(call: => Any): Unit = {
      val shown = try s"$what -> ${call}" catch {
        case e: Exception      => s"$what threw ${e.getClass.getName}: ${e.getMessage}"
        case e: AssertionError => s"$what threw ${e.getClass.getName}: ${e.getMessage}"
      }
      results += shown; ()
    }
    val logs = LogCapture.thisThread(loggerName) {
      urls.foreach { url =>
        attempt(s"get $url")(fetch.get(url))
        attempt(s"getBytes $url")(new String(fetch.getBytes(url), "UTF-8"))
        attempt(s"post $url")(fetch.post(url, "{}", "application/json"))
        attempt(s"getAsync $url")(fetch.getAsync(url).handle((body, failure) => s"$body / ${Option(failure).map(_.getClass.getName)}").join())
        fetch.noteUnexpectedContent(url, List("direct"))
      }
    }
    val series = registry.scrape().asScala.toSeq.flatMap(snapshot => snapshot.getDataPoints.asScala.map { point =>
      val labels = point.getLabels.asScala.map(l => s"${l.getName}=${l.getValue}").mkString(",")
      val value  = point match {
        case counter: io.prometheus.metrics.model.snapshots.CounterSnapshot.CounterDataPointSnapshot => counter.getValue
        case _                                                                                       => -1.0
      }
      s"${snapshot.getMetadata.getPrometheusName}{$labels} $value"
    }).sorted
    series ++ uptime.calls.asScala.toSeq ++ logs.map(e => s"${e.getLevel} ${e.getFormattedMessage}") ++
      leaf.notes.map(url => s"note $url") ++ results
  }

  private def before(phase: String, outcome: Outcome): Seq[String] =
    observe(phase, outcome, classOf[CountingHttpFetch].getName, (leaf, recorder, uptime) =>
      new MonitoringHttpFetch(new CountingHttpFetch(leaf, recorder), uptime, CinemaHosts))

  private def after(phase: String, outcome: Outcome): Seq[String] =
    observe(phase, outcome, classOf[OutcomeCounting].getName, (leaf, recorder, uptime) =>
      new HttpTelemetry(new HttpTelemetry(leaf, new OutcomeCounting(recorder)), new UptimeSampling(uptime, SpecStopwatch.Frozen, CinemaHosts)))

  for (phase <- Seq(WorkerHttpMetrics.Phase.Scrape, WorkerHttpMetrics.Phase.Enrich); outcome <- outcomes)
    "HttpTelemetry's two sinks" should s"meter the $phase phase alike on ${outcome.name}" in {
      after(phase, outcome) shouldBe before(phase, outcome)
    }

  it should "be caught breaking: a counter reading one outcome otherwise disagrees" in {
    val misread = observe(WorkerHttpMetrics.Phase.Enrich, failing(new HttpTimeoutException("x")), classOf[OutcomeCounting].getName,
      (leaf, recorder, uptime) => new HttpTelemetry(new HttpTelemetry(leaf, new OutcomeCounting(new HttpOutcomeRecorder {
        def record(outcome: String): Unit = recorder.record(if (outcome == HttpOutcome.Timeout) HttpOutcome.Other else outcome)
      })), new UptimeSampling(uptime, SpecStopwatch.Frozen, CinemaHosts)))
    misread should not be before(WorkerHttpMetrics.Phase.Enrich, failing(new HttpTimeoutException("x")))
  }

  // The two named differences, both on the async path's uptime sample when it sits right over a leaf (the web tier's
  // shape; over the counter, as the worker wires it, the counter's own stage wraps every failure alike) and neither
  // reachable from the wire: no HTTP fetch completes a future with an ExecutionException, and a fatal error ends a call
  // the page has nothing to say on.
  private def uptimeOverLeaf(outcome: Outcome, before: Boolean): Seq[String] =
    observe(WorkerHttpMetrics.Phase.Enrich, outcome, classOf[OutcomeCounting].getName, (leaf, _, uptime) =>
      if (before) new MonitoringHttpFetch(leaf, uptime, CinemaHosts)
      else new HttpTelemetry(leaf, new UptimeSampling(uptime, SpecStopwatch.Frozen, CinemaHosts)))
      .filter(_.matches("(success|failure) TMDB.*"))

  "the uptime sink" should "unwrap an ExecutionException as the counter always did" in {
    val failure = failing(new ExecutionException(new IOException("reset")))
    uptimeOverLeaf(failure, before = true) shouldBe Seq.fill(4)("success TMDB Ordinary")
    uptimeOverLeaf(failure, before = false) shouldBe Seq.fill(3)("success TMDB Ordinary") :+ "failure TMDB IOException: reset"
  }

  it should "take no sample of a call that died of an Error, sync or async" in {
    val failure = failing(new AssertionError("boom"))
    uptimeOverLeaf(failure, before = true) shouldBe Seq("success TMDB Ordinary")
    uptimeOverLeaf(failure, before = false) shouldBe empty
  }
}
