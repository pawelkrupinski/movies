package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.{InetSocketAddress, URI}

/**
 * The HTTP client itself — what it builds from the per-host policy it consults
 * ([[HostPolicies]], whose lookups HostPoliciesSpec pins). A stalled or slow
 * response body is served by a local server below; the slow TLS handshake needs a
 * real upstream and can't be reproduced in a unit test, so we assert the closest
 * reachable mechanism for it and the headers: that a
 * real client carries the connect budget its host policy names, that the built
 * request carries the policy's headers, and that a caller's explicit header wins.
 */
class RealHttpFetchSpec extends AnyFlatSpec with Matchers {

  // ── Slow-TLS connect budget (Kino Iluzjon) ────────────────────────────────
  // Iluzjon's TLS handshake runs 20-30s server-side; under the 5s default connect
  // budget every fetch died with HttpConnectTimeoutException. Its host policy gives
  // it a long connect budget, and the client the fetch routes to must carry it.

  "clientFor" should "give Iluzjon the long connect budget and everyone else the default" in {
    val http = new RealHttpFetch()
    http.clientFor("https://www.iluzjon.fn.org.pl/repertuar.html")
      .connectTimeout().orElseThrow() shouldBe HostPolicies.connectTimeoutFor("https://iluzjon.fn.org.pl/x")
    http.clientFor("https://www.multikino.pl/repertuar")
      .connectTimeout().orElseThrow() shouldBe HostPolicies.DefaultConnectTimeout
  }

  it should "carry an injected connect budget instead of the host policy's, for every host" in {
    val http = new RealHttpFetch(connectTimeoutFor = _ => java.time.Duration.ofMinutes(3))
    http.clientFor("https://127.0.0.1:8443/").connectTimeout().orElseThrow() shouldBe java.time.Duration.ofMinutes(3)
    http.clientFor("https://www.iluzjon.fn.org.pl/repertuar.html").connectTimeout().orElseThrow() shouldBe java.time.Duration.ofMinutes(3)
    http.clientFor("https://www.filmweb.pl/film/x").version() shouldBe java.net.http.HttpClient.Version.HTTP_2
  }

  it should "speak the HTTP version the host policy names, on that host's own connect budget" in {
    val http = new RealHttpFetch()
    http.clientFor("https://www.filmweb.pl/film/x").version() shouldBe java.net.http.HttpClient.Version.HTTP_2
    http.clientFor("https://restapi.helios.pl/api/x").connectTimeout().orElseThrow() shouldBe HostPolicies.DefaultConnectTimeout
    http.clientFor("https://www.multikino.pl/repertuar").version() shouldBe java.net.http.HttpClient.Version.HTTP_1_1
    http.clientFor("https://www.iluzjon.fn.org.pl/repertuar.html").version() shouldBe java.net.http.HttpClient.Version.HTTP_1_1
  }

  // ── Residential-proxy egress (Decodo static ISP) ──────────────────────────

  private def selectedPort(pc: ProxyConfig): Int =
    pc.selector.select(URI.create("https://www.multikino.pl/api/x")).get(0)
      .address().asInstanceOf[InetSocketAddress].getPort

  it should "handshake with the TLS context it was handed, on every connect budget" in {
    val tls  = TlsTrust.newContext()
    val http = new RealHttpFetch(tls = tls)
    Seq("https://www.iluzjon.fn.org.pl/repertuar.html", "https://www.multikino.pl/repertuar")
      .foreach(url => http.clientFor(url).sslContext() should be theSameInstanceAs tls)
  }

  it should "keep a context of its own when none is handed in, rather than one for the whole JVM" in {
    val url = "https://www.multikino.pl/repertuar"
    new RealHttpFetch().clientFor(url).sslContext() should not be theSameInstanceAs(new RealHttpFetch().clientFor(url).sslContext())
  }

  "ProxyConfig.pinnedTo" should "pin the selector to the chosen pool port, stickily" in {
    val pool = ProxyConfig("isp.decodo.com", Seq(10001, 10002, 10003), tools.ProxyUser("u"), tools.ProxyPassword("p"))
    val pinned = pool.pinnedTo(10002)
    // Sticky: every selection resolves to the one pinned IP — Multikino's session
    // cookie is IP-bound, so the homepage-warm + API retry must share an egress.
    pinned.port shouldBe 10002
    (1 to 5).map(_ => selectedPort(pinned)).distinct shouldBe List(10002)
  }

  it should "give distinct pool ports distinct selectors (so clients spread across IPs)" in {
    val pool = ProxyConfig("isp.decodo.com", Seq(10001, 10002, 10003), tools.ProxyUser("u"), tools.ProxyPassword("p"))
    pool.ports.map(p => selectedPort(pool.pinnedTo(p))) shouldBe List(10001, 10002, 10003)
  }

  it should "reject a port that isn't one of the pool's ports" in {
    an[IllegalArgumentException] should be thrownBy
      ProxyConfig("isp.decodo.com", Seq(10001, 10002), tools.ProxyUser("u"), tools.ProxyPassword("p")).pinnedTo(10099)
  }

  "ProxyConfig.perPort" should "yield one config pinned to each pool port (the shard egresses)" in {
    val pool = ProxyConfig("isp.decodo.com", Seq(10001, 10002, 10003), tools.ProxyUser("u"), tools.ProxyPassword("p"))
    pool.perPort.map(selectedPort) shouldBe List(10001, 10002, 10003)
  }

  // ── Proxied: the origin's 401 is a status, not an IOException ─────────────
  // Multikino's and Vue's films API answer a cold session 401 with no
  // WWW-Authenticate header. With a proxy Authenticator installed on the client,
  // java.net.http's AuthenticationFilter throws `IOException: WWW-Authenticate
  // header missing` for ANY such 401, so the status never reached the caller and
  // every expected cold call logged a WARN (~1,500 in 14 days, 2026-11-12). The
  // proxy's credentials now ride every proxied request as a preemptive
  // `Proxy-Authorization` (the JDK copies proxy-* headers onto the CONNECT and
  // strips them from the tunnelled request), so there is no Authenticator.
  "a proxied RealHttpFetch" should "answer an origin's 401 without WWW-Authenticate as HTTP 401, credentials sent up front" in {
    val proxy = com.sun.net.httpserver.HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    val seen  = new java.util.concurrent.atomic.AtomicReference[String]("")
    proxy.createContext("/", { exchange =>
      seen.set(Option(exchange.getRequestHeaders.getFirst("Proxy-Authorization")).getOrElse("none"))
      exchange.sendResponseHeaders(401, -1)
      exchange.close()
    })
    proxy.start()
    try {
      val config = ProxyConfig("127.0.0.1", Seq(proxy.getAddress.getPort), tools.ProxyUser("u"), tools.ProxyPassword("p"))
      val failure = intercept[HttpStatusException](new RealHttpFetch(proxy = Some(config)).get("http://kino.invalid/api/films"))
      failure.code shouldBe 401
      seen.get shouldBe "Basic " + java.util.Base64.getEncoder.encodeToString("u:p".getBytes(java.nio.charset.StandardCharsets.UTF_8))
    } finally proxy.stop(0)
  }

  "ProxyConfig" should "reject an empty port list (a misconfigured proxy)" in {
    an[IllegalArgumentException] should be thrownBy
      ProxyConfig("isp.decodo.com", Seq.empty, tools.ProxyUser("u"), tools.ProxyPassword("p"))
  }

  // ── Caller-supplied headers must REPLACE the defaults ─────────────────────
  // `HttpRequest.Builder.header` APPENDS. Applying caller overrides with it sent
  // BOTH values — so `WikidataClient`, which exists to satisfy Wikimedia's
  // "identify yourself" policy, was sending its polite UA *and* a Chrome string,
  // and any API that judges us by our UA saw a browser claiming to be a browser
  // twice. `setHeader` is the overwrite form.
  "buildRequest" should "let a caller override a default header instead of sending both values" in {
    val request = new RealHttpFetch().buildRequest(
      "https://example.org/x", Map("User-Agent" -> "kinowo/1.0 (contact)"))
    request.headers.allValues("User-Agent") should contain only "kinowo/1.0 (contact)"
  }

  it should "keep the defaults a caller did NOT override" in {
    val request = new RealHttpFetch().buildRequest(
      "https://example.org/x", Map("User-Agent" -> "kinowo/1.0 (contact)"))
    request.headers.allValues("Accept-Encoding") should contain only "gzip"
    request.headers.firstValue("Accept-Language").isPresent shouldBe true
  }

  it should "still send a caller header that has no default to collide with" in {
    val request = new RealHttpFetch().buildRequest(
      "https://www.wikidata.org/w/api.php", Map("Api-User-Agent" -> "kinowo/1.0"))
    request.headers.allValues("Api-User-Agent") should contain only "kinowo/1.0"
  }

  // ── Per-host identifying headers (IMDb's GraphQL CDN) ─────────────────────
  // IMDb's edge 403s every POST to caching.graphql.imdb.com that arrives without
  // `x-imdb-client-name` (see HostPoliciesSpec for the row). The header rides on
  // the host policy table so it applies at the terminal fetch and no decorator
  // in the chain can drop it — which is only observable on the built request.

  "postRequest" should "carry the host policy's headers on the POST that was being 403'd" in {
    val request = new RealHttpFetch().postRequest(
      "https://caching.graphql.imdb.com/", """{"query":"{x}"}""", "application/json")
    request.headers.allValues("x-imdb-client-name") should contain only "imdb-web-next"
    request.headers.allValues("Content-Type") should contain only "application/json"
  }

  it should "leave a POST to an unpoliced host exactly as it was" in {
    val request = new RealHttpFetch().postRequest(
      "https://query.wikidata.org/sparql", "SELECT", "application/sparql-query")
    request.headers.firstValue("x-imdb-client-name").isPresent shouldBe false
    request.headers.allValues("Content-Type") should contain only "application/sparql-query"
  }

  it should "carry the caller's headers (an API naming its tenant in one), the caller's winning over a default" in {
    val request = new RealHttpFetch().postRequest("https://api-uk.indy.systems/graphql", "{}", "application/json",
      Map("site-id" -> "10", "client-type" -> "consumer", "User-Agent" -> "indy-test"))
    request.headers.allValues("site-id") should contain only "10"
    request.headers.allValues("client-type") should contain only "consumer"
    request.headers.allValues("User-Agent") should contain only "indy-test"
  }

  "a decorator chain" should "pass a POST's headers down to the fetch that sends them, never drop them" in {
    val seen = new java.util.concurrent.atomic.AtomicReference[Map[String, String]](Map.empty)
    val leaf = new clients.tools.ConstantHttpFetch("") {
      override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String = { seen.set(headers); "ok" }
    }
    val headers = Map("site-id" -> "10")
    new RetryingHttpFetch(leaf, _ => (), attempts = 1).post("https://x/", "{}", "application/json", headers) shouldBe "ok"
    seen.get shouldBe headers
    seen.set(Map.empty)
    new FallbackHttpFetch(Seq("leaf" -> leaf), new Stopwatch(() => 0L)).post("https://x/", "{}", "application/json", headers) shouldBe "ok"
    seen.get shouldBe headers
  }

  it should "refuse a fetch that cannot send headers, rather than send the request without them" in {
    val bare = new clients.tools.ConstantHttpFetch("")
    an[UnsupportedOperationException] should be thrownBy bare.post("https://x/", "{}", "application/json", Map("site-id" -> "10"))
    bare.post("https://x/", "{}", "application/json", Map.empty) shouldBe ""
  }

  "buildRequest" should "carry the host policy's headers on the GET path too" in {
    val request = new RealHttpFetch().buildRequest("https://caching.graphql.imdb.com/x")
    request.headers.allValues("x-imdb-client-name") should contain only "imdb-web-next"
  }

  it should "let a caller's explicit header win over the host policy's" in {
    val request = new RealHttpFetch().buildRequest(
      "https://caching.graphql.imdb.com/x", Map("x-imdb-client-name" -> "caller-wins"))
    request.headers.allValues("x-imdb-client-name") should contain only "caller-wins"
  }

  // kinomalta.pl (Kino Malta Charlie Monroe) answers our Chrome/124 GET with a 519-byte `efeb-uacheck` page whose
  // script sets `efeb_js=1` and reloads; with that cookie the same request gets the 61-screening listing, from the
  // laptop and from k3s-worker-1 alike (2026-12-24). On the Filmweb fallback since 2026-12-21 without it.
  it should "send kinomalta.pl the cookie its JavaScript check sets, on the listing and the film pages" in {
    Seq("https://kinomalta.pl/seanse", "https://www.kinomalta.pl/movies/roza/").foreach { url =>
      new RealHttpFetch().buildRequest(url).headers.allValues("Cookie") should contain only "efeb_js=1"
    }
  }

  // ── getPage: where the redirects ended ─────────────────────────────────────
  // The roster audit tells a bilety24 organiser address we wire from the one
  // bilety24 now 301s it to; that needs the final URL, which `get` drops.

  private val landed = new java.util.concurrent.atomic.AtomicInteger(0)

  // A body that dribbles in over ~250 ms but does finish. What is asserted is that a body arriving in
  // pieces is read whole, not how close to a budget it can run: under the 1 s budget a loaded runner
  // lost that race, at 150 ms a chunk on CI ("bytes received: 23", run 37993027475) and at 50 ms
  // locally beside five other modules' tests (2026-10-19), so it is read under a roomy budget.
  private def dribble(exchange: com.sun.net.httpserver.HttpExchange): Unit = {
    val chunks = Seq("<html>", "<body>", "Kino", "</body>", "</html>")
    exchange.sendResponseHeaders(200, chunks.map(_.length).sum.toLong)
    chunks.foreach { chunk =>
      exchange.getResponseBody.write(chunk.getBytes(java.nio.charset.StandardCharsets.UTF_8))
      exchange.getResponseBody.flush()
      Thread.sleep(50)
    }
    exchange.close()
  }
  private def respond(code: Int, headers: (String, String)*)(body: String)(exchange: com.sun.net.httpserver.HttpExchange): Unit = {
    headers.foreach { case (k, v) => exchange.getResponseHeaders.add(k, v) }
    val bytes = body.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    exchange.sendResponseHeaders(code, if bytes.isEmpty then -1 else bytes.length.toLong)
    if bytes.nonEmpty then exchange.getResponseBody.write(bytes)
    exchange.close()
  }

  private def withServer(test: String => Unit): Unit = {
    val server = com.sun.net.httpserver.HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    // A handler of its own per exchange: the stalled bodies below hold theirs until the server stops.
    val handlers = java.util.concurrent.Executors.newCachedThreadPool()
    server.setExecutor(handlers)
    val stopped = new java.util.concurrent.CountDownLatch(1)
    // Status and headers, the first bytes of a 1000-byte body, then nothing until the server stops.
    def stall(exchange: com.sun.net.httpserver.HttpExchange): Unit = {
      exchange.sendResponseHeaders(200, 1000)
      exchange.getResponseBody.write("<html>".getBytes(java.nio.charset.StandardCharsets.UTF_8))
      exchange.getResponseBody.flush()
      stopped.await()
      exchange.close()
    }
    val base = s"http://127.0.0.1:${server.getAddress.getPort}"
    server.createContext("/organizator/old-slug-477", e => respond(301, "Location" -> s"$base/organizator/new-slug-477")("")(e))
    server.createContext("/organizator/new-slug-477", e => respond(200)("<h1>Kino Baszta</h1>")(e))
    server.createContext("/gone", e => respond(404)("")(e))
    // A redirect that moves the request onto ANOTHER local address — the shape of the
    // sfr.pl answer that 301'd Kino Kreska's listing POST to 127.0.0.1. `localhost` is
    // a different host from the 127.0.0.1 the request was sent to, so the hop moves it.
    server.createContext("/moved-to-localhost", e =>
      respond(301, "Location" -> s"http://localhost:${server.getAddress.getPort}/landed")("")(e))
    server.createContext("/landed", e => { landed.incrementAndGet(); respond(200)("landed")(e) })
    // 301/302 turn a POST into a GET, as browsers (and the JDK's own redirect filter) do.
    server.createContext("/form", e => respond(302, "Location" -> "/method")("")(e))
    server.createContext("/method", e => respond(200)(e.getRequestMethod)(e))
    // A JSON document served as a web page (the content type says markup, the body does not), JSON as itself, and a reply with no type at all.
    server.createContext("/json-as-page", e => respond(200, "Content-Type" -> "text/html; charset=utf-8")("""{"a":1}""")(e))
    server.createContext("/json", e => respond(200, "Content-Type" -> "application/json")("""{"a":1}""")(e))
    server.createContext("/untyped", e => respond(200)("""{"a":1}""")(e))
    server.createContext("/stalled-body", e => stall(e))
    server.createContext("/slow-body", e => dribble(e))
    server.start()
    try test(base) finally { stopped.countDown(); server.stop(0); handlers.shutdownNow(); () }
  }

  "getReply" should "report the URL a redirect ended on, with the page served there" in withServer { base =>
    val page = FetchedPage.of(s"$base/organizator/old-slug-477", new RealHttpFetch().getReply(s"$base/organizator/old-slug-477", Map.empty))
    page.finalUrl shouldBe s"$base/organizator/new-slug-477"
    page.body shouldBe "<h1>Kino Baszta</h1>"
  }

  it should "fail a non-2xx the way get does" in withServer { base =>
    val thrown = the [HttpStatusException] thrownBy new RealHttpFetch().getReply(s"$base/gone", Map.empty)
    thrown.code shouldBe 404
  }

  // ── Redirects onto a local address are refused, never followed ─────────────
  // sfr.pl has been reported answering Kino Kreska's listing POST with `301 Location:
  // 127.0.0.1`. Following it sends the request to whatever listens on the worker's
  // own loopback; refusing it fails the read with the reason in the message, which
  // is what reaches the scrape's error on /uptime.

  "a redirect onto a local address" should "be refused before anything is sent there" in withServer { base =>
    landed.set(0)
    val thrown = the [RefusedRedirectException] thrownBy
      new RealHttpFetch().post(s"$base/moved-to-localhost", "a=1", "application/x-www-form-urlencoded")
    thrown.getMessage should include ("301")
    thrown.getMessage should include ("localhost")
    landed.get shouldBe 0
  }

  it should "be refused on the GET and async paths too" in withServer { base =>
    landed.set(0)
    a [RefusedRedirectException] should be thrownBy new RealHttpFetch().get(s"$base/moved-to-localhost")
    a [RefusedRedirectException] should be thrownBy new RealHttpFetch().getReply(s"$base/moved-to-localhost", Map.empty)
    val async = the [java.util.concurrent.ExecutionException] thrownBy
      new RealHttpFetch().getAsync(s"$base/moved-to-localhost").get()
    async.getCause shouldBe a [RefusedRedirectException]
    landed.get shouldBe 0
  }

  "a redirect" should "turn a POST into a GET on a 302, resolving a relative Location" in withServer { base =>
    new RealHttpFetch().post(s"$base/form", "a=1", "application/x-www-form-urlencoded") shouldBe "GET"
  }

  "RedirectGuard.refusal" should "refuse a hop onto a loopback, wildcard or private address" in {
    def refusal(to: String) =
      RedirectGuard.refusal(URI.create("https://www.sfr.pl/heroapp/terms/rest/load"), URI.create(to), LiteralAddress.IsLocal)
    Seq("http://127.0.0.1/heroapp/terms/rest/load", "https://localhost/x", "http://[::1]/x", "http://0.0.0.0/x",
        "http://10.20.0.11:9428/x", "http://192.168.1.1/x", "http://169.254.169.254/latest/meta-data",
        "http://app.localhost/x")
      .foreach(to => withClue(to)(refusal(to)) shouldBe defined)
  }

  it should "let a hop between public hosts, or within one local host, through" in {
    RedirectGuard.refusal(URI.create("http://sfr.pl/x"), URI.create("https://www.sfr.pl/x"), LiteralAddress.IsLocal) shouldBe None
    RedirectGuard.refusal(URI.create("http://127.0.0.1:9000/a"), URI.create("http://127.0.0.1:9000/b"), LiteralAddress.IsLocal) shouldBe None
    // A host NAME is never resolved: only a literal address or a localhost name is judged.
    RedirectGuard.refusal(URI.create("https://www.sfr.pl/x"), URI.create("https://bilety.sfr.pl/x"), LiteralAddress.IsLocal) shouldBe None
  }

  // ── A body that stalls after its headers ──────────────────────────────────
  // Up to JDK 25 a request's timeout covers only the wait for the response HEADERS, so a
  // body that stalled after them held HttpClient.send for good (JDK 26+ times the body
  // too; the build targets Java 21). Every read gets a whole-exchange deadline (connect +
  // headers + body): the host's connect budget plus its request budget, failing as the
  // same HttpTimeoutException a header-phase timeout does (or, when the JDK's own body timer wins, its IOException).

  private val requestBudget = java.time.Duration.ofSeconds(1)
  private def tightFetch = new RealHttpFetch(requestTimeoutFor = _ => requestBudget)
  private def roomyFetch = new RealHttpFetch(requestTimeoutFor = _ => java.time.Duration.ofSeconds(30))
  // The local server's host has the default connect budget.
  private val deadline = HostPolicies.DefaultConnectTimeout.plus(requestBudget)

  /** `read`'s failure and how long it took to come, bounded so a hanging read fails the spec instead of hanging it. */
  private def timedFailure(read: => Any): (Throwable, java.time.Duration) = {
    val started = System.nanoTime()
    // A thread of its own: a read that hangs keeps it, never a pool thread another suite needs.
    val reader  = java.util.concurrent.Executors.newSingleThreadExecutor()
    val result  = try java.util.concurrent.CompletableFuture.supplyAsync(() => scala.util.Try(read), reader).get(deadline.toMillis * 4, java.util.concurrent.TimeUnit.MILLISECONDS)
                  finally reader.shutdownNow()
    val elapsed = java.time.Duration.ofNanos(System.nanoTime() - started)
    result.failed.getOrElse(fail(s"the read succeeded: $result")) -> elapsed
  }

  private def unwrapped(failure: Throwable): Throwable = failure match {
    case wrapper @ (_: java.util.concurrent.ExecutionException | _: java.util.concurrent.CompletionException)
        if wrapper.getCause != null => unwrapped(wrapper.getCause)
    case other => other
  }

  "a body that stalls after its headers" should "time out get, post and getAsync within the host's budget" in withServer { base =>
    val reads: Seq[(String, () => Any)] = Seq(
      "get"      -> (() => tightFetch.get(s"$base/stalled-body")),
      "post"     -> (() => tightFetch.post(s"$base/stalled-body", "{}")),
      "getAsync" -> (() => tightFetch.getAsync(s"$base/stalled-body").get()),
    )
    reads.foreach { case (name, read) =>
      withClue(name) {
        val (failure, elapsed) = timedFailure(read())
        // Whichever timer fires first: our whole-exchange deadline fails it as an HttpTimeoutException; on JDK 26+ the
        // JDK's own body timer can beat it and cut the body short as a plain IOException ("bytes received: 6"). Both are
        // the read failing inside the bound instead of hanging, and every caller handles them as one failed read.
        unwrapped(failure) shouldBe an [java.io.IOException]
        elapsed.compareTo(requestBudget) should be >= 0
        elapsed.compareTo(deadline.plusSeconds(3)) should be < 0
      }
    }
  }

  "a slow body that finishes" should "still be read whole" in withServer { base =>
    roomyFetch.get(s"$base/slow-body") shouldBe "<html><body>Kino</body></html>"
    roomyFetch.getAsync(s"$base/slow-body").get() shouldBe "<html><body>Kino</body></html>"
  }

  // ── A blocking read on a ForkJoinPool worker ──────────────────────────────
  // CompletableFuture.get on a ForkJoinPool worker first RUNS async tasks queued on that
  // worker (ForkJoinPool.helpAsyncBlocker), on the waiting thread, inside the wait. The
  // identity capture fans its reads out with CompletableFuture.runAsync, each holding a
  // HostPacing slot while it reads: a waiting read picked up a queued one, which waited for
  // a slot its own thread's outer frames held — two IMDb POSTs deadlocked 23+ minutes at
  // 0% CPU (JDK 27, thread dump 2026-10-07). This gate is that slot: held across the read,
  // and wanted again by the task queued behind it.

  "a read on a ForkJoinPool worker" should "wait for its response without running the worker's queued tasks" in withServer { base =>
    val pool = new java.util.concurrent.ForkJoinPool(1)
    val gate = new java.util.concurrent.Semaphore(1)
    try {
      val reader = java.util.concurrent.CompletableFuture.supplyAsync(() => {
        gate.acquire()
        try {
          // Queued on this worker; it can only run once the read is done and the gate is free.
          java.util.concurrent.CompletableFuture.runAsync(() => { gate.acquire(); gate.release() }, pool)
          new RealHttpFetch().get(s"$base/slow-body")
        } finally gate.release()
      }, pool)
      reader.get(SpecBound.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe "<html><body>Kino</body></html>"
    } finally pool.shutdownNow()
  }

  // ── A connect timeout names the connect budget ────────────────────────────
  // IssuerCertificateFetchingSpec (run 4360) failed on a loopback HTTPS fetch whose log read "timed out after 30s":
  // the REQUEST budget, printed for every timeout, while the 5 s connect budget (TCP plus the TLS handshake) was what
  // ran out. The listener below accepts the TCP connect and never answers the ClientHello, so only the handshake can
  // time out; the log must name that budget, not the 30 s one.

  "a handshake that never completes" should "be logged as a connect timeout on the connect budget" in {
    val listener = new java.net.ServerSocket(0, 50, java.net.InetAddress.getLoopbackAddress)
    val held     = new java.util.concurrent.ConcurrentLinkedQueue[java.net.Socket]
    val acceptor = java.util.concurrent.Executors.newSingleThreadExecutor()
    acceptor.execute(() => { scala.util.Try(while true do held.add(listener.accept())); () })
    try {
      val fetch = new RealHttpFetch(requestTimeoutFor = _ => java.time.Duration.ofSeconds(30),
        connectTimeoutFor = _ => java.time.Duration.ofMillis(300))
      val (failure, _) = timedFailure(fetch.get(s"https://127.0.0.1:${listener.getLocalPort}/"))
      val timeout = unwrapped(failure)
      timeout shouldBe a [java.net.http.HttpConnectTimeoutException]
      val line = fetch.replies.failureLine("GET", s"https://127.0.0.1:${listener.getLocalPort}/", timeout)
      line should include ("connect")
      line should include ("after 300ms")
      line should not include "30s"
    } finally {
      listener.close()
      acceptor.shutdownNow()
      held.forEach(_.close())
    }
  }

  "getReply" should "report the content type the reply carries, and none when it carries none" in withServer { base =>
    val http = new RealHttpFetch()
    val typed = http.getReply(s"$base/json-as-page", Map.empty)
    (typed.body, typed.contentType) shouldBe (("""{"a":1}""", Some("text/html; charset=utf-8")))
    http.getReply(s"$base/json", Map.empty).contentType shouldBe Some("application/json")
    http.postReply(s"$base/json-as-page", "{}", "application/json").contentType shouldBe Some("text/html; charset=utf-8")
    val untyped = http.getReply(s"$base/untyped", Map.empty)
    (untyped.body, untyped.contentType) shouldBe (("""{"a":1}""", None))
  }

  it should "carry the response headers, names lower-cased, and the URL it was served from" in withServer { base =>
    val reply = new RealHttpFetch().getReply(s"$base/json", Map.empty)
    reply.header("Content-Type") shouldBe Some("application/json")
    reply.headers.keys.forall(name => name == name.toLowerCase(java.util.Locale.ROOT)) shouldBe true
    reply.finalUrl shouldBe Some(s"$base/json")
    reply.servedFrom("ignored") shouldBe s"$base/json"
  }

  it should "carry a refusal's headers on its exception" in withServer { base =>
    val thrown = the [HttpStatusException] thrownBy new RealHttpFetch().getReply(s"$base/gone", Map.empty)
    thrown.headers should contain key "date"
  }

  // Far past the slow body's under-a-second answer: only a deadlocked read gets near it.
  private val SpecBound = java.time.Duration.ofSeconds(20)
}
