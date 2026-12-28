package tools

import java.util.concurrent.atomic.AtomicReference
import tools.concurrent.SerialRunner

import play.api.libs.json.{JsValue, Json}
import settings.CdpBrowserBinary

import java.net.URI
import java.net.http.HttpResponse.BodyHandlers
import java.net.http.WebSocket.Listener
import java.net.http.{HttpClient, HttpRequest, WebSocket}
import java.nio.file.{Files, Path, Paths}
import java.time.Duration
import java.util.Comparator
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, Executors, TimeUnit}
import scala.util.control.NonFatal

/**
 * Minimal headless-Chrome driver used by `PageJsBehaviourSpec` to run
 * regression tests against the JavaScript on the rendered Twirl pages.
 * Drives Chrome over the DevTools Protocol via WebSocket (java.net.http).
 *
 * Why not Playwright/Puppeteer: this repository is Scala-only with no npm.
 * Adding a JS test runner would bring node, a separate build step, and
 * cross-tool wiring just to assert on a handful of DOM behaviours.
 * CDP-over-WebSocket gives us the same surface — drive a real browser,
 * observe a real DOM — without leaving the JVM.
 *
 * Lifecycle: callers `Chrome.tryStart()` once per spec (typically in
 * `beforeAll`), then `openPage(htmlFile) { page => … }` per test for an
 * isolated tab. The tab is closed at the end of each block; the Chrome
 * process is closed when the spec finishes. `tryStart` returns `None`
 * when Chrome isn't installed locally — callers should `cancel` cleanly
 * so CI that lacks a browser doesn't fail the whole suite — and THROWS
 * when an installed Chrome fails to start, which is a failure.
 */
object Chrome {

  /** Locations the headless test infra knows how to find a CDP-speaking
   *  browser executable. Covers macOS / Linux / common Docker images
   *  for Chrome, Chromium, and Microsoft Edge (Chromium-based, same
   *  CDP wire format). */
  private val CandidatePaths: Seq[String] = Seq(
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/Applications/Chromium.app/Contents/MacOS/Chromium",
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
    "/usr/bin/google-chrome",
    "/usr/bin/google-chrome-stable",
    "/usr/bin/chromium",
    "/usr/bin/chromium-browser",
    "/usr/bin/microsoft-edge",
    "/usr/bin/microsoft-edge-stable",
    "/opt/microsoft/msedge/microsoft-edge"
  )

  /** Resolve a browser binary. `browser` — `CDP_BROWSER_BIN`, which the caller resolved from
   *  its configuration — wins so CI can point at a specific Chrome / Edge version installed at
   *  a non-standard path (the GH Actions matrix sets this per job). Otherwise scan
   *  `CandidatePaths` for the first executable hit. */
  def findExecutable(browser: Option[CdpBrowserBinary]): Option[Path] = {
    val envOverride = browser.map(_.value).filter(Files.isExecutable)
    envOverride.orElse(
      CandidatePaths.iterator.map(Paths.get(_)).find(Files.isExecutable)
    )
  }

  /** An HTTP(S) forward proxy Chrome should route every request through, with
   *  Basic credentials supplied over CDP (`Fetch.authRequired` →
   *  `Fetch.continueWithAuth`) rather than embedded in `--proxy-server` —
   *  modern Chrome ignores inline `user:pass@` there. See [[Chrome.tryStart]]. */
  final case class ProxyConfig(host: String, port: Int, user: String, pass: String)

  /** Launch a headless Chrome on a free port. Returns `None` when no
   *  Chrome binary is reachable on this machine.
   *
   *  `proxy`, when given, adds `--proxy-server` so every request routes
   *  through it (auth handled per-page in `openPage`; see [[ProxyConfig]]).
   *  Used by [[OgCardGenerator]] to route through a residential IP —
   *  GitHub Actions' own datacenter IP ranges are Cloudflare Bot-Fight-Mode
   *  material (2026-09-15 CI outage, root-caused via `loadFailureDiagnostic`
   *  to `fight_mode: true` on both zones, which Cloudflare's own docs confirm
   *  has NO custom-rule skip/bypass at all).
   *
   *  `spoofHeadlessUserAgent`, when true, strips "Headless" from the
   *  User-Agent every page sends (via `Emulation.setUserAgentOverride` in
   *  `openPage`, computed from THIS Chrome's own real UA so it can never go
   *  stale as the runner's "stable" Chrome auto-updates). Used by
   *  [[OgCardGenerator]] because a SEPARATE Cloudflare rule added 2026-09-16
   *  (see `project_headless_chrome_full_crawl_2026_09_15` — a site-wide
   *  challenge on both zones for any self-identifying headless UA, added to
   *  stop an unrelated crawler) started challenging this generator's own
   *  Chrome too: `--headless` Chrome's default UA contains `HeadlessChrome/…`,
   *  which is exactly the substring that rule matches on. Confirmed
   *  2026-09-18: every leg of the weekly regen failed instantly (first
   *  request, no warm-up) on the Cloudflare challenge page, while a bare
   *  `curl` with a normal UA through the SAME proxy got a clean 200 — so the
   *  residential proxy (which already defeats Bot-Fight-Mode's IP scoring)
   *  was never the problem here, the UA string was. The Free plan has no
   *  TLS/JA3 fingerprinting or ML bot score behind this rule, so a plain
   *  string substitution is enough — no launch-flag/stealth arms race
   *  needed. */
  def tryStart(browser: Option[CdpBrowserBinary], proxy: Option[ProxyConfig] = None, spoofHeadlessUserAgent: Boolean = false): Option[Chrome] =
    findExecutable(browser).flatMap { exe =>
    val userDirectory = TempDirectories.create("chrome-cdp-test-")
    val pb = new ProcessBuilder(launchArguments(exe, userDirectory, proxy)*).redirectErrorStream(true)
    val process = pb.start()
    // Drain stdout/stderr so the buffer never fills up and blocks Chrome, keeping its last lines: a browser that
    // dies mid-suite says why in them (see `Chrome.gone`).
    val output = new OutputTail(OutputTailLines)
    val drain = DedicatedThreads.future {
      val in = new java.io.BufferedReader(new java.io.InputStreamReader(process.getInputStream))
      try {
        var line = in.readLine()
        while line != null do { output.add(line); line = in.readLine() }
      } catch { case NonFatal(_) => () }
    }
    activePort(process, userDirectory) match {
    case Some(port) =>
      // Print the Chrome version + binary path to the test log so any
      // "passes locally / fails on CI" failure has a one-liner diff on
      // the version that ran. Chrome's `/json/version` endpoint returns
      // it as JSON. See [[feedback-ci-chrome-version-drift]].
      var userAgentOverride: Option[String] = None
      try {
        val info = httpGet(s"http://$Loopback:$port/json/version")
        val version = """"Browser":\s*"([^"]+)"""".r.findFirstMatchIn(info).map(_.group(1)).getOrElse("unknown")
        System.err.println(s"[CdpDriver] Chrome=$version path=$exe")
        if spoofHeadlessUserAgent then
          userAgentOverride = """"User-Agent":\s*"([^"]+)"""".r.findFirstMatchIn(info)
            .map(_.group(1).replace("HeadlessChrome", "Chrome"))
      } catch { case NonFatal(_) => () }
      Some(new Chrome(process, port, userDirectory, proxy, userAgentOverride, output))
    case None =>
      // Installed but not started is a FAILURE, not "Chrome not installed": callers
      // cancel on None, which hid a start that timed out as a skipped spec.
      val exited = Option.when(!process.isAlive)(process.exitValue())
      // What Chrome printed is why it died: an exit 133 (its own CHECK crash) once failed Main #2146 with no word.
      // Read to its EOF BEFORE `destroyForcibly`, which closes the process's stdout even when it has already exited:
      // whatever the drain had not read yet was lost, and the failure quoted nothing (Main #2155, #2164).
      if exited.isDefined then scala.util.Try(scala.concurrent.Await.ready(drain, SpecTimeouts.Io))
      process.destroyForcibly()
      deleteProfile(userDirectory)
      val printed = output.text
      throw new IllegalStateException(
        s"Chrome at $exe did not open its DevTools port within ${LaunchTimeoutMs / 1000}s" +
          exited.fold("")(code => s" (exited with $code)") +
          (if printed.isEmpty then "" else s"; its last output:\n$printed"))
    }
  }

  /** The Chrome command line: headless, sandbox-less, a profile of its own, DevTools on a port it picks itself. */
  private def launchArguments(exe: Path, userDirectory: Path, proxy: Option[ProxyConfig]): Seq[String] =
    Seq(
      exe.toString,
      "--headless",
      "--disable-gpu",
      "--no-sandbox",
      "--hide-scrollbars",
      // Shared memory in the profile's temp directory, not /dev/shm: a Docker container's /dev/shm is 64 MB
      // unless the run says otherwise (ci-runner's job containers do not), and the page suites' Chromes, run
      // in parallel, outgrew it -- the browser died mid-suite, its tabs' DevTools connections reset and every
      // later `/json/new` was refused (precommit-check run 3260, 2026-10-27), and a Chrome launched into the full
      // /dev/shm exited at once with 133, its CHECK crash (Main #2146; reproduced: 133 with /dev/shm filled, 0 with
      // this flag). A no-op off Linux.
      "--disable-dev-shm-usage",
      "--mute-audio",
      "--disable-background-networking",
      "--disable-default-apps",
      "--disable-extensions",
      "--disable-sync",
      // Anchored origin allow-list — without this, Chrome 111+ rejects
      // WebSocket handshakes from clients that don't send an Origin
      // header (our java.net.http.WebSocket doesn't) with a 403.
      "--remote-allow-origins=*",
      // 0: CHROME picks a free port and binds it in one step, and writes it to
      // `DevToolsActivePort` in its own profile — see `activePort`.
      "--remote-debugging-port=0",
      s"--user-data-dir=${userDirectory.toString}"
    ) ++ proxy.map(p => s"--proxy-server=http://${p.host}:${p.port}")
      ++ Seq("about:blank")

  /** How many of Chrome's last output lines a dead browser's failure quotes. */
  private val OutputTailLines = 20

  /** The last `size` lines a process wrote, for the failure that names why it died. */
  private[tools] final class OutputTail(size: Int) {
    private val lines  = new java.util.ArrayDeque[String]()
    private val writer = new SerialRunner
    def add(line: String): Unit = writer.run {
      lines.addLast(line)
      if lines.size > size then lines.removeFirst()
    }
    def text: String = writer.run(String.join("\n", lines))
  }

  private[tools] def deleteProfile(profile: Path): Unit =
    try Files.walk(profile).sorted(Comparator.reverseOrder()).forEach(p =>
      try Files.deleteIfExists(p) catch { case NonFatal(_) => () })
    catch { case NonFatal(_) => () }

  /** The address DevTools listens on: an explicit IPv4 loopback, never `localhost`,
   *  which may resolve to `::1` — the family a Chrome falls back to when the IPv4 port
   *  is taken. */
  private[tools] val Loopback = "127.0.0.1"

  /** How long a launch may take to open its DevTools port: one [[SpecTimeouts.Io]]. On a
   *  machine running several agents' builds a cold Chrome start took over the old 10s, and
   *  the spec then cancelled as "Chrome not installed". */
  private val LaunchTimeoutMs = SpecTimeouts.Io.toMillis

  /** The DevTools port `process` bound, read from `DevToolsActivePort` in its OWN
   *  profile directory — so it is this process's port and no other's.
   *
   *  It used to be chosen here (bind port 0, read it, close, pass it to Chrome) and
   *  probed at `localhost`. Between the close and Chrome's bind, any process could take
   *  the port — another agent's Chrome among them. Chrome then logs `bind() failed:
   *  Address already in use`, listens on `[::1]` instead and runs on, while the probe
   *  reached the OTHER Chrome over IPv4 and drove it: tabs opened in a stranger's
   *  browser, until its owner's spec finished and closed it under ours ("Output
   *  closed" mid-run). A port taken by anything else read as a Chrome that never
   *  started, and the spec cancelled. Reproduced by hand: a second Chrome given a
   *  held port answered on ::1 while `/json/version` on the port was the first's.
   *
   *  None when the process exits or the deadline passes first. */
  private[tools] def activePort(process: Process, profile: Path): Option[Int] = {
    val file     = profile.resolve("DevToolsActivePort")
    val deadline = System.nanoTime() / 1000000 + LaunchTimeoutMs
    var port     = Option.empty[(Int, String)]
    while port.isEmpty && process.isAlive && System.nanoTime() / 1000000 < deadline do {
      port = scala.util.Try(Files.readAllLines(file)).toOption.collect {
        case lines if lines.size >= 2 && lines.get(0).trim.forall(_.isDigit) && lines.get(0).trim.nonEmpty =>
          (lines.get(0).trim.toInt, lines.get(1).trim)
      }
      if port.isEmpty then Thread.sleep(50)
    }
    // Answering, and as the browser that wrote the file: its own browser endpoint.
    port.filter { case (p, browserPath) =>
      scala.util.Try(httpGet(s"http://$Loopback:$p/json/version")).toOption.exists(_.contains(s"$p$browserPath"))
    }.map(_._1)
  }

  /** `scheme://host[:port]` of `url` — the key Chrome's per-origin storage is filed under — or none for a URL with no
   *  host (`about:blank`, `data:`), which has no storage of its own: Chrome 158 refuses the `about://null` a join made
   *  of it (Main #2586, ChromeOriginSpec). */
  private[tools] def originOf(url: String): Option[String] = {
    val uri = URI.create(url)
    Option(uri.getHost).map { host =>
      val port = if uri.getPort == -1 then "" else s":${uri.getPort}"
      s"${uri.getScheme}://$host$port"
    }
  }

  private[tools] def httpGet(url: String): String = {
    val client = HttpClient.newHttpClient()
    val request = HttpRequest.newBuilder(URI.create(url))
      .timeout(Duration.ofMillis(SpecTimeouts.Io.toMillis))
      .build()
    client.send(request, BodyHandlers.ofString()).body()
  }

  private[tools] def httpPut(url: String): String = {
    val client = HttpClient.newHttpClient()
    val request = HttpRequest.newBuilder(URI.create(url))
      .timeout(Duration.ofMillis(SpecTimeouts.Io.toMillis))
      .PUT(HttpRequest.BodyPublishers.noBody())
      .build()
    client.send(request, BodyHandlers.ofString()).body()
  }
}

/** A running Chrome process; opens isolated tabs per test. */
class Chrome private[tools] (
                              process: Process,
                              port: Int,
                              userDataDirectory: Path,
                              proxy: Option[Chrome.ProxyConfig] = None,
                              userAgentOverride: Option[String] = None,
                              output: Chrome.OutputTail = new Chrome.OutputTail(0)
                            ) extends AutoCloseable {
  /** For the launch spec: which browser process and DevTools port this driver holds. */
  private[tools] def browserPid: Long = process.pid()
  private[tools] def debuggingPort: Int = port

  /** Open `url` in a fresh tab, run `body`, then close the tab. The page
   *  is loaded synchronously — `body` runs after `document.readyState`
   *  is `complete`, so DOMContentLoaded handlers (buildIndex, the
   *  boot-time applyFilters() in _sharedJs) have fired.
   *
   *  The tab starts on an origin with EMPTY localStorage. A fresh tab is
   *  not a fresh origin: every tab on one test server shares one store, so
   *  whatever an earlier test left there (a `disabledCinemas` list switching
   *  off every cinema on the grid, a sync flag a wait then trusted) leaked
   *  into whichever test ran next — a test passed alone and failed in a
   *  group. `reload()` inside one test keeps its store, as a browser does.
   *
   *  When `tryStart` was given a `proxy`, this also enables `Fetch` with
   *  `handleAuthRequests`, which surfaces the proxy's 407 as a
   *  `Fetch.authRequired` event instead of Chrome showing a (headless-inert)
   *  native credentials prompt that would otherwise hang the navigation
   *  forever — `Fetch.continueWithAuth` answers it with the configured
   *  Basic credentials. Only the `source: "Proxy"` challenge is answered;
   *  a same-origin auth challenge (our own site has none) gets the default
   *  (unauthenticated) response rather than leaking the proxy password to
   *  an arbitrary origin.
   *
   *  Callers usually point at `TestHttpServer.baseUrl + "/some/path"`.
   *  Avoid file:// — `history.replaceState` (used by the date-filter ↔
   *  URL sync to rewrite `?date=`) throws SecurityError on file:// origins,
   *  which silently aborts the rest of the handler in production code. */
  def openPage[T](url: String)(body: CdpPage => T): T = {
    // Open a blank tab first, then navigate via CDP. Chrome ≥ 130 silently
    // ignores the URL passed to `/json/new?<URL>` on some platforms (CI
    // runners with the latest stable) — the tab lands on `about:blank`,
    // which has an opaque origin (localStorage denied, scripts not
    // executed against the test server) and produces null `#film-grid`
    // queries that look like phantom page failures. Driving the navigation
    // through `Page.navigate` over CDP is the supported path that doesn't
    // depend on the legacy query-string URL.
    val newTab =
      try Json.parse(Chrome.httpPut(s"http://${Chrome.Loopback}:$port/json/new"))
      catch { case e: java.io.IOException if !process.isAlive => throw gone(e) }
    val wsUrl  = (newTab \ "webSocketDebuggerUrl").as[String]
    val tabId  = (newTab \ "id").as[String]
    val page = new CdpPage(URI.create(wsUrl))
    try {
      page.send("Page.enable")
      page.send("Runtime.enable")
      // `Emulation.setUserAgentOverride` is stateless (no `Emulation.enable`
      // needed, same as `setDeviceMetricsOverride` below) and never touches
      // the `Network` domain — a domain this driver avoids entirely (a
      // `Network.setExtraHTTPHeaders` call once broke CI outright while
      // working fine locally; see git history around 2026-09-15).
      userAgentOverride.foreach { ua =>
        page.send("Emulation.setUserAgentOverride", Json.obj("userAgent" -> ua))
      }
      proxy.foreach(authenticateProxy(page, _))
      Chrome.originOf(url).foreach { origin =>
        page.send("Storage.clearDataForOrigin", Json.obj("origin" -> origin, "storageTypes" -> "local_storage"))
      }
      page.send("Page.navigate", Json.obj("url" -> url))
      // Wait for DOMContentLoaded so any inline `addEventListener
      // ('DOMContentLoaded', …)` registrations have fired. A short poll
      // is simpler and more reliable than wiring up CDP events.
      page.waitFor("document.readyState === 'complete'")
      body(page)
    } finally {
      try page.close() catch { case NonFatal(_) => () }
      try Chrome.httpGet(s"http://${Chrome.Loopback}:$port/json/close/$tabId") catch { case NonFatal(_) => () }
    }
  }

  /** Answers the proxy's auth challenge over `Fetch`, and passes every other paused request through. */
  private def authenticateProxy(page: CdpPage, p: Chrome.ProxyConfig): Unit = {
    // `patterns` is REQUIRED for `Fetch.authRequired` to fire at all — an
    // empty/omitted `patterns` looked like "auth-only interception" but
    // instead left Fetch interception fully inert: no event ever arrived
    // and `Page.navigate` itself hung (confirmed locally, no `patterns` ⇒
    // 30s timeout on the navigate reply; matches how Puppeteer's own
    // `page.authenticate()` is wired — `patterns: [{urlPattern: "*"}]`).
    // Matching everything means every request now pauses at
    // `Fetch.requestPaused` too, so that has to be answered as well —
    // with a bare `continueRequest` (no modification), it is a pass-through.
    page.onEvent("Fetch.requestPaused") { params =>
      page.send("Fetch.continueRequest", Json.obj("requestId" -> (params \ "requestId").as[String]))
    }
    page.onEvent("Fetch.authRequired") { params =>
      val requestId = (params \ "requestId").as[String]
      val isProxy   = (params \ "authChallenge" \ "source").asOpt[String].contains("Proxy")
      val response  =
        if isProxy then Json.obj("response" -> "ProvideCredentials", "username" -> p.user, "password" -> p.pass)
        else Json.obj("response" -> "Default")
      page.send("Fetch.continueWithAuth", Json.obj("requestId" -> requestId, "authChallengeResponse" -> response))
    }
    page.send("Fetch.enable", Json.obj("handleAuthRequests" -> true, "patterns" -> Json.arr(Json.obj("urlPattern" -> "*"))))
  }

  /** The browser process itself has exited: no tab of it can open again, so the failure says so, with the exit
   *  code and what Chrome last printed, instead of a bare "Connection refused" per test. */
  private def gone(cause: Throwable): IllegalStateException = {
    val printed = output.text
    new IllegalStateException(
      s"Chrome (pid ${process.pid()}) exited with ${process.exitValue()} mid-suite: not an assertion about the page." +
        (if printed.isEmpty then "" else s" Its last output:\n$printed"),
      cause)
  }

  override def close(): Unit = {
    try process.destroy() catch { case NonFatal(_) => () }
    if !process.waitFor(3, TimeUnit.SECONDS) then process.destroyForcibly()
    // Best-effort cleanup of the temp user-data directory. Don't fail the
    // spec if a lock file lingers — Chrome occasionally holds one open
    // for a tick after the process exits.
    Chrome.deleteProfile(userDataDirectory)
  }
}

object CdpPage {
  /** The most of one `waitFor` evaluate's round-trip charged to its budget. A
   *  one-line expression answers in 1–25 ms even on a busy machine; anything
   *  past this is the renderer not running, not the page being slow. */
  private[tools] val NormalEvalRoundTripMs = 250L

  /** What Chrome answers an evaluate that reached the page while it was swapping
   *  documents (a reload or navigation the page itself started). */
  private[tools] val NavigatedMidEvaluate = "Inspected target navigated or closed"

  /** [[CdpPage.waitFor]]'s loop, over any check. A check that lands mid-navigation
   *  counts as "not yet": the new document is on its way, and a page that really
   *  closed fails the next check on its lost connection instead. */
  private[tools] def pollUntil(waitingFor: String, timeoutMs: Int, pollMs: Int)(check: () => Boolean): Unit = {
    var chargedMs = 0L
    while true do {
      val pollStart = System.nanoTime()
      val met =
        try check()
        catch { case e: RuntimeException if Option(e.getMessage).exists(_.contains(NavigatedMidEvaluate)) => false }
      if met then return
      if chargedMs >= timeoutMs then
        throw new RuntimeException(s"Timed out after ${timeoutMs}ms waiting for: $waitingFor")
      val evalMs = (System.nanoTime() - pollStart) / 1000000
      Thread.sleep(pollMs)
      val sleptMs = (System.nanoTime() - pollStart) / 1000000 - evalMs
      chargedMs += math.min(evalMs, NormalEvalRoundTripMs) + sleptMs
    }
  }
}

/** One CDP page session. Synchronous request/response over the WebSocket,
 *  plus best-effort dispatch of unsolicited events (messages with a
 *  `method` but no `id`) to a handler registered via [[onEvent]] — needed
 *  for `Fetch.authRequired`, which Chrome sends on its own initiative
 *  rather than in reply to any call this driver made. */
class CdpPage private[tools] (uri: URI) extends AutoCloseable {
  /** Why Chrome's end of this connection went away, once it has: every later call
   *  fails naming it (see [[send]]). */
  private val lostBecause = new AtomicReference[Option[String]](None)
  private val idGen = new AtomicInteger(0)
  private val pending = new ConcurrentHashMap[Int, CompletableFuture[JsValue]]()
  private val eventHandlers = new ConcurrentHashMap[String, JsValue => Unit]()
  private val buffer  = new StringBuilder()

  // Dispatches CDP events off the WebSocket's own delivery thread (see onText
  // below for why that's required) WITHOUT spawning a fresh OS thread per
  // event. A proxied page's `Fetch.enable({patterns: [...]})` (see
  // Chrome.openPage) pauses EVERY subresource request — posters, CSS, JS, the
  // lot — so a real repertoire page fires dozens of these per load. The
  // blank-poster bug this pool was first credited with fixing (2026-09-15,
  // ~1/3 of a regen PR's cards shipping blank) was NOT thread-creation
  // overhead or GH Actions' 2-core runners having less headroom to service
  // the spawned threads — swapping a thread per event for this pool
  // shipped and, per fdb7299de's commit message, made no measurable
  // difference to the failure rate. The real cause was `send`'s WebSocket
  // race (see sendLock below): whichever thread ran a Fetch.requestPaused
  // handler — spawned or pooled — called `send` back in concurrently with
  // whatever thread was mid-navigation, and the two raced on the one socket.
  // This pool is still a real, if minor, efficiency win over spawning a
  // Thread per event; it just isn't what fixed the blank posters.
  private val eventPool = Executors.newFixedThreadPool(4)

  /** Register `handler` to run whenever Chrome sends the CDP event `method`
   *  (e.g. `"Fetch.authRequired"`), passed that event's `params`. At most one
   *  handler per method — a second registration replaces the first, which is
   *  fine for this driver's one-handler-per-page usage. */
  def onEvent(method: String)(handler: JsValue => Unit): Unit = eventHandlers.put(method, handler)

  private val ws: WebSocket = HttpClient.newHttpClient()
    .newWebSocketBuilder()
    .connectTimeout(Duration.ofSeconds(5))
    .buildAsync(uri, new Listener {
      override def onOpen(ws: WebSocket): Unit = { ws.request(Long.MaxValue); super.onOpen(ws) }
      override def onClose(ws: WebSocket, statusCode: Int, reason: String): java.util.concurrent.CompletionStage[?] = {
        connectionLost(s"close frame $statusCode${Option(reason).filter(_.nonEmpty).fold("")(r => s" ($r)")}")
        null
      }
      override def onError(ws: WebSocket, error: Throwable): Unit =
        connectionLost(s"${error.getClass.getSimpleName}: ${error.getMessage}")
      override def onText(ws: WebSocket, data: CharSequence, last: Boolean): java.util.concurrent.CompletionStage[?] = {
        buffer.append(data)
        if last then {
          val text = buffer.toString
          buffer.setLength(0)
          val message = Json.parse(text)
          (message \ "id").asOpt[Int] match {
            case Some(id) => Option(pending.remove(id)).foreach(_.complete(message))
            // Chrome's own word that this page's target is gone (closed, or its
            // renderer crashed): the socket may stay open, and nothing sent on it will
            // ever be answered.
            case None if (message \ "method").asOpt[String].contains("Inspector.detached") =>
              connectionLost(s"Inspector.detached: ${(message \ "params" \ "reason").asOpt[String].getOrElse("?")}")
            case None     =>
              for
                method  <- (message \ "method").asOpt[String]
                handler <- Option(eventHandlers.get(method))
              do {
                val params = (message \ "params").getOrElse(Json.obj())
                // MUST run off this thread: java.net.http's WebSocket listener
                // delivers messages one at a time and won't invoke onText again
                // until this call returns, so a handler that calls back into
                // `send` (as the proxy-auth handler does) would deadlock
                // waiting for a reply that this same blocked thread is the
                // only one able to deliver. Hit locally: `Fetch.continueWithAuth`
                // from inside this callback timed out at 30s every time.
                eventPool.execute(() => try handler(params) catch { case NonFatal(_) => () })
              }
          }
        }
        null
      }
    }).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)

  // `java.net.http.WebSocket` allows only ONE outstanding send at a time per
  // socket — a second `sendText` before the first's returned CompletableFuture
  // completes throws `IllegalStateException: Send pending`. `send()` used to
  // call `ws.sendText` unsynchronized, which was fine while only ONE thread
  // (the caller) ever called it — but a proxied page's `Fetch.enable` now
  // pauses every subresource, and each `Fetch.requestPaused`/`authRequired`
  // handler runs on `eventPool` (a SEPARATE thread from whichever thread is
  // mid-navigation) and calls `send` right back in to continue it. Two
  // threads calling `send` at once — routine on any page with more than a
  // couple of concurrent resource loads — raced on the shared socket and hit
  // exactly that exception, observed live (2026-09-15) as `document.
  // readyState` itself timing out: a `Fetch.continueRequest` that lost the
  // race never went out, so the paused resource, and the whole page, never
  // finished loading. This was misread at first as residential-proxy
  // instability (network jitter has the same "some pages just hang"
  // symptom) — the giveaway was this exact exception in a retry log, a
  // signature no network condition produces. Only the WRITE needs
  // serializing; each call still waits on its OWN reply future independently,
  // so concurrent CDP round-trips (multiple in-flight sends, replies arriving
  // in any order) are unaffected.
  private val sendLock = new SerialRunner // the socket takes one send at a time: whoever finds it idle sends, the others queue

  /** Issue a CDP method call and return the `result` field of the reply.
   *  Blocks the caller until the reply arrives or 30s elapses. */
  def send(method: String, parameters: JsValue = Json.obj()): JsValue = {
    lostBecause.get.foreach(why => throw lost(method, why))
    val id  = idGen.incrementAndGet()
    val fut = new CompletableFuture[JsValue]()
    pending.put(id, fut)
    val message = Json.obj("id" -> id, "method" -> method, "params" -> parameters).toString
    val reply =
      try {
        sendLock.run { ws.sendText(message, true).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) }
        fut.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      } catch {
        case e: java.util.concurrent.ExecutionException if lostBecause.get.isDefined || ws.isOutputClosed =>
          throw lost(method, lostBecause.get.getOrElse(String.valueOf(e.getCause)))
      }
    (reply \ "error").asOpt[JsValue].foreach { err =>
      throw new RuntimeException(s"CDP error from $method: ${Json.stringify(err)}")
    }
    (reply \ "result").asOpt[JsValue].getOrElse(Json.obj())
  }

  private def connectionLost(why: String): Unit = {
    if lostBecause.get.isEmpty then lostBecause.set(Some(why))
    // Every call still waiting on a reply fails now, not at its 30s timeout.
    pending.values.forEach(_.completeExceptionally(new java.io.IOException(why)))
    pending.clear()
  }

  private def lost(method: String, why: String) =
    new RuntimeException(s"Chrome closed this page's DevTools connection before $method could run ($why) — " +
      "the tab or its renderer is gone (crashed, killed, or closed): not an assertion about the page.")

  /** Destroy this page's target from Chrome's side, as a crash or an outside kill
   *  would — for the spec that the next call says so. */
  private[tools] def closeTargetFromChrome(): Unit = {
    val id = uri.getPath.split('/').last
    Chrome.httpGet(s"http://${uri.getHost}:${uri.getPort}/json/close/$id")
  }

  /** Evaluate `js` in the page and return the unwrapped value. Throws if
   *  the JS itself threw — that's the test's signal that the page is
   *  in an unexpected shape. */
  def eval(js: String): JsValue = {
    val parameters = Json.obj(
      "expression"    -> js,
      "returnByValue" -> true,
      "awaitPromise"  -> true
    )
    val result = send("Runtime.evaluate", parameters)
    (result \ "exceptionDetails").asOpt[JsValue].foreach { exception =>
      throw new RuntimeException(s"JS exception evaluating [$js]: ${Json.stringify(exception)}")
    }
    (result \ "result" \ "value").asOpt[JsValue].getOrElse(Json.obj())
  }

  /** Run the page script `resource` ([[PageScripts]]) ahead of every document this
   *  tab loads from now on, before the page's own scripts — what a fetch stub that
   *  must see the boot's own requests needs. `prelude`, one line of configuration
   *  (`window.__paneFailing = […]`), runs just before it. */
  def installScript(resource: String, prelude: String = ""): Unit =
    send("Page.addScriptToEvaluateOnNewDocument", Json.obj("source" -> (prelude + "\n" + PageScripts.source(resource))))

  /** [[installScript]], and run it in the document already loaded too: for a helper
   *  API (pure definitions, no side effects of its own) a spec calls straight away
   *  and still has after a reload. */
  def useScript(resource: String): Unit = {
    installScript(resource)
    eval(PageScripts.source(resource))
  }

  def evalString(js: String): String = eval(js).as[String]
  def evalInt(js: String):    Int    = eval(js).as[Int]
  def evalBool(js: String):   Boolean = eval(js).as[Boolean]

  /** Poll until `js` evaluates truthy. Used at page-open time to wait
   *  for `document.readyState === 'complete'`; can also be used by tests
   *  that need to wait for a debounced filter pass to settle.
   *
   *  `timeoutMs` is the time the PAGE gets to reach the state, not wall time.
   *  On a loaded machine the renderer is sometimes not run at all for seconds
   *  (descheduled, or paged back in from swap), and an evaluate sent meanwhile
   *  just blocks until it runs again — 2–21 s freezes measured with several sbt
   *  builds on one laptop (see `CdpWaitForSpec`). Time an evaluate spends past a
   *  normal round-trip is that freeze, so it isn't charged; the sleeps between
   *  polls are, since the page runs during them. The timeout is only declared
   *  on a poll taken AFTER the budget is spent, never on a stale one. A page
   *  busy in its own JS blocks the evaluate the same way, but the [[SpecTimeouts.Io]] reply
   *  timeout in [[send]] still bounds that. A poll that lands while the page is
   *  swapping documents is "not yet" (see [[CdpPage.pollUntil]]). */
  def waitFor(js: String, timeoutMs: Int = SpecTimeouts.Settle.toMillis.toInt, pollMs: Int = 50): Unit =
    CdpPage.pollUntil(js, timeoutMs, pollMs)(() => evalBool(s"!!($js)"))

  /** Reload and wait for the NEW document, not merely for A document.
   *
   *  Waiting on `document.readyState === 'complete'` alone is satisfied by the
   *  document being replaced — it is 'complete' too — so a reload that had not yet
   *  swapped returned immediately and handed the caller a page still running the
   *  OLD load. Whatever the caller then waited for was really waiting for the
   *  reload as well, and on a loaded runner the page load ate the budget: CI,
   *  2026-09-05, `PageJsBehaviourSpec` timed out after 2000ms on the
   *  server-state reconcile while the same test passed locally every time.
   *
   *  Stamping the outgoing document and waiting for the stamp to be GONE is
   *  positive evidence of the swap, so no sleep has to guess at it. */
  def reload(): Unit = replaceDocument(send("Page.reload"))

  /** Go to `url` in this tab and wait for the NEW document — same stamp as
   *  [[reload]], for the same reason. Keeps the origin's localStorage, which is
   *  what a spec walking one visitor across pages needs. */
  def navigate(url: String): Unit = replaceDocument(send("Page.navigate", Json.obj("url" -> url)))

  /** Run `js`, which makes the PAGE leave its document (a picker setting
   *  `location`, a button whose handler reloads), and wait for the NEW document —
   *  same stamp as [[reload]]. Waiting instead on something the new document says
   *  (`document.documentElement.lang === 'de'`) polls through the moment it has
   *  committed but not yet parsed `<html>`, where that root is null and the check
   *  throws (see `CdpNavigateBySpec`); the stamp check reads nothing of the page. */
  def navigateBy(js: String): Unit = replaceDocument(eval(js))

  private def replaceDocument(go: => Any): Unit = {
    eval("window.__cdpReloadStamp = 1")
    go
    waitFor("typeof window.__cdpReloadStamp === 'undefined' && document.readyState === 'complete'")
  }

  /** Capture the current viewport as PNG bytes returned Base64-encoded.
   *  Chrome encodes the screenshot that way over the CDP wire, so this
   *  passes the encoded string through verbatim — callers decode with
   *  `java.util.Base64.getDecoder.decode(...)` and write to disk with
   *  `Files.write(...)`. Used by `tools.MobileScreenshots` to produce
   *  per-viewport renders of the navbar / page chrome. */
  def screenshot(): String = {
    val res = send("Page.captureScreenshot", Json.obj("format" -> "png"))
    (res \ "data").as[String]
  }

  /** Override the viewport (CSS pixel) size and force a relayout. Used
   *  by `MobileLayoutSpec` to drive the same rendered page through a
   *  range of phone widths (320 → 575 px). `deviceScaleFactor = 0`
   *  means "use the host's default DPR" which keeps text-metrics
   *  realistic; `mobile = true` so the page sees the same
   *  `pointer: coarse` media-query truthiness as a real phone.
   *
   *  CDP's `setDeviceMetricsOverride` triggers a synchronous resize +
   *  layout in the renderer; by the time the call returns,
   *  `getBoundingClientRect()` reports the new geometry. No extra
   *  wait is needed. */
  def setViewport(width: Int, height: Int): Unit = {
    send("Emulation.setDeviceMetricsOverride", Json.obj(
      "width"  -> width,
      "height" -> height,
      "deviceScaleFactor" -> 0,
      "mobile" -> true
    ))
  }

  /** Desktop counterpart to `setViewport`: same CDP call, but with
   *  `mobile = false` so the page is laid out under desktop CSS branches
   *  (`@media (hover: hover)`, `pointer: fine`, no `--mobile-scale`
   *  shrinking). Used by the desktop layout sweep to drive the page
   *  through 1280 / 1440 / 1920 px widths and assert the navbar fits
   *  one row with zero horizontal overflow at every common desktop
   *  size. Reset with `Emulation.clearDeviceMetricsOverride` when the
   *  caller is done — same pattern as the mobile sweep. */
  def setDesktopViewport(width: Int, height: Int): Unit = {
    send("Emulation.setDeviceMetricsOverride", Json.obj(
      "width"  -> width,
      "height" -> height,
      "deviceScaleFactor" -> 0,
      "mobile" -> false
    ))
  }

  /** Return once the page has rendered two more frames. A resize (or any
   *  change a listener reacts to) is handled in a frame's rendering steps —
   *  resize events, then rAF callbacks — so past the second frame every
   *  listener the first one queued has run and its layout has landed. The
   *  positive signal a fixed "let it settle" sleep only guessed at. */
  def awaitRenderedFrame(): Unit =
    eval("new Promise(done => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")

  override def close(): Unit =
    try ws.sendClose(WebSocket.NORMAL_CLOSURE, "bye").get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    catch { case NonFatal(_) => () }
    finally {
      try ws.abort() catch { case NonFatal(_) => () }
      eventPool.shutdownNow()
    }
}
