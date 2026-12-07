package tools

import clients.tools.{AnyMethodByUrlHttpFetch, FakeHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class CountingHttpFetchSpec extends AnyFlatSpec with Matchers {

  private def recordingFetch(outcome: () => String) = {
    val seen = mutable.ListBuffer.empty[String]
    val fetch = new CountingHttpFetch(new AnyMethodByUrlHttpFetch(_ => outcome()), (o: String) => { seen += o; () })
    (fetch, seen)
  }

  private def ok        = () => "body"
  private def status(c: Int) = () => throw new HttpStatusException(c, "GET", "u", None)

  "CountingHttpFetch" should "record success for a normal return and pass the body through" in {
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

  it should "classify connection-layer errors as connection_error" in {
    val cases: Seq[Throwable] = Seq(
      new java.net.ConnectException("refused"),
      new java.net.UnknownHostException("nope"),
      new java.net.SocketException("reset"),
      new javax.net.ssl.SSLHandshakeException("tls"),
      new java.io.IOException("generic io"))
    cases.foreach { ex =>
      val (fetch, seen) = recordingFetch(() => throw ex)
      a [Throwable] should be thrownBy fetch.get("u")
      withClue(s"$ex: ") { seen.toList shouldBe List(HttpOutcome.ConnectionError) }
    }
  }

  it should "classify an unrelated error as other, still re-throwing it" in {
    val (fetch, seen) = recordingFetch(() => throw new IllegalStateException("weird"))
    a [IllegalStateException] should be thrownBy fetch.get("u")
    seen.toList shouldBe List(HttpOutcome.Other)
  }

  // AdaptiveTimeoutScraper interrupts an overrun scrape, and the fetch in flight ends before the host answered
  // (CallerCancelled). Counted as `other` it read as an unexplained failure of the far side.
  it should "classify a call its caller interrupted or cancelled as cancelled, sync and async" in {
    Seq[Throwable](new InterruptedException, new java.util.concurrent.CancellationException).foreach { ex =>
      val (fetch, seen) = recordingFetch(() => throw ex)
      a [Throwable] should be thrownBy fetch.get("u")
      withClue(s"$ex: ") { seen.toList shouldBe List(HttpOutcome.Cancelled) }
    }
    val seen = mutable.ListBuffer.empty[String]
    val cancelled = new java.util.concurrent.CompletableFuture[String]
    val fetch = new CountingHttpFetch(new AnyMethodByUrlHttpFetch(_ => ok()) {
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
    val (fetch, seen) = recordingFetch(() => { n += 1; if (n <= 3) throw new HttpStatusException(429, "GET", "u", None) else "body" })
    (1 to 4).foreach(_ => try fetch.get("u") catch { case _: HttpStatusException => () })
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
    val fetch = new CountingHttpFetch(new AnyMethodByUrlHttpFetch(_ => ok()), recorder("none"))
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
    val fetch = new MemoizedHttpFetch(new CountingHttpFetch(new FakeHttpFetch("ocine-html-shell"), (o: String) => { seen += o; () }))
    HttpRead.jsonObject(fetch, ocineDetail)(o => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List(HttpOutcome.Success, HttpOutcome.UnexpectedContent)
  }

  it should "leave an HTML page read as HTML a plain success" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = new CountingHttpFetch(new FakeHttpFetch("ocine-html-shell"), (o: String) => { seen += o; () })
    HttpRead.page(fetch, ocineDetail) should startWith ("<")
    seen.toList shouldBe List(HttpOutcome.Success)
  }

  it should "be in `all`, so its series is seeded" in {
    HttpOutcome.all should contain (HttpOutcome.UnexpectedContent)
  }
}
