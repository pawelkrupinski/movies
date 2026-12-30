package tools

import play.api.libs.json.JsObject
import clients.tools.{AnyMethodByUrlHttpFetch, FakeHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class OutcomeCountingSpec extends AnyFlatSpec with Matchers {

  private def counted(delegate: HttpFetch, recorder: HttpOutcomeRecorder): HttpFetch =
    new HttpTelemetry(delegate, new OutcomeCounting(recorder))

  private def recordingFetch(outcome: () => String) = {
    val seen = mutable.ListBuffer.empty[String]
    val fetch = counted(new AnyMethodByUrlHttpFetch(_ => outcome()), (o: String) => { seen += o; () })
    (fetch, seen)
  }

  private def ok        = () => "body"
  private def status(c: Int) = () => throw new HttpStatusException(c, "GET", "u", None)

  "the outcome-counting telemetry" should "record success for a normal return and pass the body through" in {
    val (fetch, seen) = recordingFetch(ok)
    fetch.get("u") shouldBe "body"
    seen.toList shouldBe List(HttpOutcome.Success)
  }

  // The named codes each get their own series because they mean opposite things:
  // a 404 is the RT/Metacritic slug probe working as designed, a 403 is a host
  // refusing us. Aggregated as one `http_4xx` line, a rising 403 hides behind the
  // 404 noise floor.
  it should "give each probable 4xx code its own outcome" in {
    val expected = Seq(
      400 -> HttpOutcome.Http400,
      401 -> HttpOutcome.Http401,
      403 -> HttpOutcome.Http403,
      404 -> HttpOutcome.Http404,
      410 -> HttpOutcome.Http410,
      429 -> HttpOutcome.Http429)
    expected.foreach { case (code, outcome) =>
      val (fetch, seen) = recordingFetch(status(code))
      a [HttpStatusException] should be thrownBy fetch.get("u")
      withClue(s"status $code: ") { seen.toList shouldBe List(outcome) }
    }
  }

  it should "fold an improbable 4xx into the residual bucket" in {
    Seq(409, 422, 451).foreach { code =>
      val (fetch, seen) = recordingFetch(status(code))
      a [HttpStatusException] should be thrownBy fetch.get("u")
      withClue(s"status $code: ") { seen.toList shouldBe List(HttpOutcome.Http4xx) }
    }
  }

  // Seeding the Prometheus grid walks `all`; a label the classifier can emit but
  // `all` omits would draw a Grafana line that pops in mid-chart.
  it should "list every outcome it can classify in `all`" in {
    val classified = Seq(400, 401, 403, 404, 410, 429, 409, 503)
      .map(c => HttpOutcome.classify(new HttpStatusException(c, "GET", "u", None)))
    classified.distinct.foreach(o => withClue(s"$o missing from all: ") { HttpOutcome.all should contain (o) })
  }

  it should "classify 5xx" in {
    val (fetch, seen) = recordingFetch(status(503))
    a [HttpStatusException] should be thrownBy fetch.get("u")
    seen.toList shouldBe List(HttpOutcome.Http5xx)
  }

  it should "classify connect and read timeouts as timeout" in {
    val (connect, seenC) = recordingFetch(() => throw new java.net.http.HttpConnectTimeoutException("connect"))
    a [java.net.http.HttpTimeoutException] should be thrownBy connect.get("u")
    seenC.toList shouldBe List(HttpOutcome.Timeout)

    val (read, seenR) = recordingFetch(() => throw new java.net.http.HttpTimeoutException("read"))
    a [java.net.http.HttpTimeoutException] should be thrownBy read.get("u")
    seenR.toList shouldBe List(HttpOutcome.Timeout)
  }

  /** A fetch that throws `failure` is counted once, as `outcome`, and still throws. */
  private def shouldCount(failure: Throwable, outcome: String): Unit = {
    val (fetch, seen) = recordingFetch(() => throw failure)
    a [Throwable] should be thrownBy fetch.get("u")
    withClue(s"$failure: ") { seen.toList shouldBe List(outcome) }
    ()
  }

  it should "classify connection-layer errors as connection_error" in {
    val cases: Seq[Throwable] = Seq(
      new java.net.ConnectException("refused"),
      new java.net.UnknownHostException("nope"),
      new java.net.SocketException("reset"),
      new javax.net.ssl.SSLHandshakeException("tls"),
      new java.io.IOException("generic io"))
    cases.foreach(shouldCount(_, HttpOutcome.ConnectionError))
  }

  it should "classify an unrelated error as other, still re-throwing it" in {
    val (fetch, seen) = recordingFetch(() => throw new IllegalStateException("weird"))
    a [IllegalStateException] should be thrownBy fetch.get("u")
    seen.toList shouldBe List(HttpOutcome.Other)
  }

  // AdaptiveTimeoutScraper interrupts an overrun scrape, and the fetch in flight ends before the host answered
  // (CallerCancelled). Counted as `other` it read as an unexplained failure of the far side.
  it should "classify a call its caller interrupted or cancelled as cancelled, sync and async" in {
    Seq[Throwable](new InterruptedException, new java.util.concurrent.CancellationException).foreach(shouldCount(_, HttpOutcome.Cancelled))
    val seen = mutable.ListBuffer.empty[String]
    val cancelled = new java.util.concurrent.CompletableFuture[String]
    val fetch = counted(new AnyMethodByUrlHttpFetch(_ => ok()) {
      override def getAsync(url: String): java.util.concurrent.CompletableFuture[String] = cancelled
    }, (o: String) => { seen += o; () })
    val pending = fetch.getAsync("u")
    cancelled.cancel(true)
    a [java.util.concurrent.CompletionException] should be thrownBy pending.join()
    seen.toList shouldBe List(HttpOutcome.Cancelled)
    HttpOutcome.all should contain (HttpOutcome.Cancelled)
  }

  it should "count getBytes and post as well, forwarding getBytes to the delegate's bytes" in {
    val (fetch, seen) = recordingFetch(ok)
    new String(fetch.getBytes("u"), "UTF-8") shouldBe "body"
    fetch.post("u", "b", "application/json") shouldBe "body"
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.Success)
  }

  it should "count each retry separately — three 429s then a success is 3+1 entries" in {
    // The decorator is call-per-attempt; the retry loop lives above it, so a
    // caller that re-invokes on failure produces one entry per attempt.
    var n = 0
    val (fetch, seen) = recordingFetch(() => { n += 1; if n <= 3 then throw new HttpStatusException(429, "GET", "u", None) else "body" })
    (1 to 4).foreach(_ => try { fetch.get("u"); () } catch { case _: HttpStatusException => () })
    seen.toList shouldBe List(HttpOutcome.Http429, HttpOutcome.Http429, HttpOutcome.Http429, HttpOutcome.Success)
  }

  it should "record each attempt through the recorder its request URL selects" in {
    // The worker's recorder labels an attempt with the external service its URL reaches, so the
    // counter must hand every attempt's URL over — including the async fan-out's.
    val seen = mutable.ListBuffer.empty[(String, String)]
    def recorder(url: String): HttpOutcomeRecorder = new HttpOutcomeRecorder {
      def record(outcome: String): Unit = { seen += (url -> outcome); () }
      override def forRequest(requestUrl: String): HttpOutcomeRecorder = recorder(requestUrl)
    }
    val fetch = counted(new AnyMethodByUrlHttpFetch(_ => ok()), recorder("none"))
    fetch.get("https://a.example/1")
    fetch.post("https://b.example/2", "b", "application/json")
    fetch.getAsync("https://c.example/3").join()
    seen.toList shouldBe List(
      "https://a.example/1" -> HttpOutcome.Success,
      "https://b.example/2" -> HttpOutcome.Success,
      "https://c.example/3" -> HttpOutcome.Success)
  }

  // Ocine Girona answered film details with a web app's HTML shell (fixture: the body worker-es logged on 2026-12-05).
  // The wire said 200, so the attempt is a success, and the JSON read that could not parse it adds `unexpected_content`:
  // the source's metric shows the page that was not the data, through any decorator between the read and this counter.
  private val ocineDetail = "https://tickets.ocinegirona.es/api/v1/pelicula/11260?lang=es"

  "a JSON read answered with an HTML page" should "record unexpected_content beside the wire's success" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = new MemoizedHttpFetch(counted(new FakeHttpFetch("ocine-html-shell"), (o: String) => { seen += o; () }))
    HttpRead.json(fetch, ocineDetail)((o: JsObject) => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
  }

  // A note is no request: a pacer, gate, budget or breaker between the read and the counter must not take a slot (or
  // wait, or count a call) for it -- only the GET it is about went through their hook.
  it should "reach the counter without going through a decorator's request hook" in {
    val seen    = mutable.ListBuffer.empty[String]
    val hooks   = mutable.ListBuffer.empty[String]
    val counter = counted(new FakeHttpFetch("ocine-html-shell"), (o: String) => { seen += o; () })
    val pacer = new ForwardingHttpFetch {
      protected def next(url: String): HttpFetch = { require(url.nonEmpty); counter }
      protected def around[T](url: String)(call: HttpFetch => T): T = { hooks += url; call(next(url)) }
    }
    HttpRead.json(pacer, ocineDetail)((o: JsObject) => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
    hooks.toList shouldBe List(ocineDetail)
  }

  it should "leave an HTML page read as HTML a plain success" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = counted(new FakeHttpFetch("ocine-html-shell"), (o: String) => { seen += o; () })
    HttpRead.page(fetch, ocineDetail) should startWith ("<")
    seen.toList shouldBe List(HttpOutcome.Success)
  }

  it should "be in `all`, so its series is seeded" in {
    HttpOutcome.all should contain (HttpOutcome.UnexpectedContent)
  }

  // A JSON body is not what makes a reply unexpected when the server says it is a page: the content type travels with the
  // reply (HttpFetch.getReply), and the same decision (MarkupBody) counts it.
  private def typedFetch(contentType: Option[String], body: String): HttpFetch =
    new clients.tools.FixedReplyHttpFetch(HttpReply(body, contentType))

  private def jsonReadCounted(fetch: HttpFetch): List[String] = {
    val seen = mutable.ListBuffer.empty[String]
    val _ = HttpRead.json(counted(fetch, (o: String) => { seen += o; () }), "u")((o: JsObject) => ReadOutcome.Answered(o))
    seen.toList
  }

  "a JSON read whose reply says it is HTML" should "record unexpected_content though the body is JSON" in {
    jsonReadCounted(typedFetch(Some("text/html; charset=UTF-8"), """{"a":1}""")) shouldBe
      List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
  }

  it should "leave application/json, other types and a missing type a plain success" in {
    Seq(Some("application/json"), Some("text/plain"), Some("application/octet-stream"), None).foreach { contentType =>
      withClue(s"$contentType: ") { jsonReadCounted(typedFetch(contentType, """{"a":1}""")) shouldBe List(HttpOutcome.Success) }
    }
  }

  "a POSTed JSON read answered with a page" should "record unexpected_content" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = counted(htmlPost, (o: String) => { seen += o; () })
    val _ = HttpRead.postJson(fetch, "u", "{}")((o: Probe) => ReadOutcome.Answered(o))
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
  }

  /** Any JSON object, decoded: these reads are about the transport, not a shape. */
  private final case class Probe(a: Option[Int])
  private given play.api.libs.json.Reads[Probe] = play.api.libs.json.Json.reads[Probe]

  /** A leaf answering every POST with JSON its content type calls a page. */
  private def htmlPost: HttpFetch = typedFetch(Some("text/html"), """{"a":1}""")

  // Filmweb answers an unknown film with an empty 204 (none), and its JSON through the same counted read as any other.
  "jsonUnlessEmpty" should "answer none for an empty body and count an HTML page as unexpected_content" in {
    val seen  = mutable.ListBuffer.empty[String]
    val count: HttpOutcomeRecorder = (o: String) => { seen += o; () }
    val empty = HttpRead.jsonUnlessEmpty(counted(new AnyMethodByUrlHttpFetch(_ => ""), count), "u", "none")((o: Probe) => ReadOutcome.Answered(o))
    empty shouldBe a [ReadOutcome.Absent]
    seen.toList shouldBe List(HttpOutcome.Success)
    seen.clear()
    val page = HttpRead.jsonUnlessEmpty(counted(new FakeHttpFetch("ocine-html-shell"), count), ocineDetail, "none")((o: Probe) => ReadOutcome.Answered(o))
    page shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
  }

  // Someone must act on a source answering a page where JSON was asked: ERROR, naming the URL masked (CLAUDE.md, Log levels).
  it should "say at ERROR, with the URL masked, that a page answered where JSON was asked, and record it as the end of the note" in {
    val seen    = mutable.ListBuffer.empty[String]
    val counting = new OutcomeCounting((o: String) => { seen += o; () })
    val url     = s"https://unexpected-content-${java.util.UUID.randomUUID()}.test/x?api_key=SECRET"
    var ended   = false
    val lines   = ClassLog.of(classOf[OutcomeCounting]).addedBy("unexpected-content-")({ ended = counting.noteUnexpectedContent(url) })
    ended shouldBe true
    seen.toList shouldBe List(HttpOutcome.UnexpectedContent)
    lines.map(_._1) shouldBe List("error")
    lines.head._2 should (startWith ("HTTP https://unexpected-content-") and endWith ("answered a page where JSON was asked (unexpected content)") and not include "SECRET")
  }
}
