package tools

import testsupport.SourceTrees
import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

import play.api.mvc.Result
import play.api.test.Helpers.{contentAsBytes, contentType, defaultAwaitTimeout, headers, status}

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.concurrent.Future
import scala.util.control.NonFatal

/**
 * Minimal embedded HTTP server used by `PageJsBehaviourSpec` to serve
 * rendered Twirl HTML over `http://localhost:<freePort>`. file:// URLs
 * can't host the page for CDP-driven tests because `history.replaceState`
 * (called by the date-filter ↔ URL sync to rewrite `?date=`) throws a
 * SecurityError on file://: the target URL isn't same-origin with the
 * served file's directory-scoped origin.
 *
 * Backed by JDK's `com.sun.net.httpserver.HttpServer` — no Play, no
 * dependency, no port collision (binds to a free port and exposes it via
 * `baseUrl`). Routes are a `PartialFunction[String, String]` so the test
 * can express the path-to-body mapping declaratively.
 */
class TestHttpServer(
  routes: PartialFunction[String, String],
  // Escape hatch for a route `routes` can't express: it is a
  // path-to-body map with no method or header awareness, which is fine for
  // GET-only fixture pages but not for a REST API that answers differently by
  // verb (`PUT`/`DELETE /api/me/:country/hidden-films/:title`) or by request
  // header (a conditional `GET` needing a real 304 — `FixtureServerMain`'s JSON
  // API). Tried BEFORE `routes`; returns whether it wrote a response (and so
  // short-circuits it) — false falls through unchanged. Defaults to never
  // matching, so every existing caller (a `routes`-only construction) is
  // completely unaffected.
  dynamicRoute: HttpExchange => Boolean = _ => false,
  // Serve requests concurrently rather than on the JDK server's one dispatcher
  // thread — for a route that holds one request back (a lagging network) while
  // the next one overtakes it, which one thread would make impossible.
  concurrent: Boolean = false,
) extends AutoCloseable {
  private val server: HttpServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
  /** The web assets the `/assets/` routes serve, as Play's Assets controller does. */
  private val AssetsDirectory = SourceTrees("web/src/main/assets").path

  // THE CLASSLOADER OF WHOEVER BUILT THIS SERVER, pinned onto every handler
  // thread below. Under `sbt runMain` the application's classes and its
  // `reference.conf` / `application.conf` are reachable only through sbt's own
  // loader, which sbt installs as the CONTEXT classloader of the thread running
  // `main` — and nowhere else. `com.sun.net.httpserver` starts its own threads,
  // which inherit the JVM's system loader instead, so anything a route renders
  // that reaches for configuration by the context loader finds an empty config.
  //
  // What that looks like is worth spelling out, because it is unrecognisable:
  // the first render to touch `routes.Assets.versioned` (every page does, via
  // `_favicon`) initialises Play's global `StaticAssetsMetadata`, which reads
  // `Configuration` and throws `No configuration setting found for key 'play'`
  // with the origin "system properties" — the tell that `ConfigFactory.load()`
  // found no reference.conf at all. Every route then fails identically, whatever
  // it renders. It stayed hidden for as long as it did because `main` happened
  // to render one page eagerly before serving, warming that global on the right
  // thread; making that render lazy removed the warm-up and took the whole
  // browser and mobile suite down at once (2026-08-30).
  private val ownerLoader: ClassLoader = Thread.currentThread.getContextClassLoader

  server.createContext("/", new HttpHandler {
    override def handle(exception: HttpExchange): Unit = {
      Thread.currentThread.setContextClassLoader(ownerLoader)
      try AnyThrowable.captured {
        val path = exception.getRequestURI.getPath
        val rawQ = exception.getRequestURI.getRawQuery
        // Routes match on the path-plus-query, because several tests boot a
        // page with a parameter already in `location.search` (`/?date=tomorrow`)
        // and the route has to see it. Path-only routes (`/`,
        // `/movie/{slug}`) don't come through with a query attached, so they keep
        // matching on the bare path — `routeKey` is the path verbatim when
        // there's no query at all.
        val routeKey = if rawQ == null then path else s"$path?$rawQ"
        // `/assets/*` is served from the web app's assets directory on disk
        // (`web/src/main/assets/*`, the same source Play's Assets controller
        // serves in prod) so the rendered page can load `js/shared/` + the
        // inline-linked CSS in the test the same way prod does. Tests that
        // call `js/shared/` functions (hideFilm, applyFilters, …) or assert on
        // rendered geometry need this — without `js/shared/` every CDP eval hits
        // `ReferenceError: <fn> is not defined`. HTML routes still come from
        // `routes`; assets always fall through to disk.
        // Fixed diagnostic endpoint, independent of `routes`: echoes back the
        // request's own `User-Agent` header as the plain-text body. Lets a
        // CDP-driven spec assert on what header a real browser navigation
        // actually sent, e.g. that `Chrome.tryStart`'s `spoofHeadlessUserAgent`
        // strips "Headless" on the wire (see `CdpUserAgentSpec`).
        if dynamicRoute(exception) then {
          // handled — dynamicRoute already wrote the response and closed nothing;
          // `finally exception.close()` below still runs.
        } else if path == "/__echo-user-agent" then {
          val header = Option(exception.getRequestHeaders.getFirst("User-Agent")).getOrElse("")
          TestHttpServer.respond(exception, 200, header.getBytes(StandardCharsets.UTF_8), Some("text/plain; charset=UTF-8")): Unit
        } else if path.startsWith("/assets/") then {
          serveAsset(exception, path)
        } else {
          routes.lift(routeKey) match {
          case Some(html) =>
            TestHttpServer.respond(exception, 200, html.getBytes(StandardCharsets.UTF_8), Some("text/html; charset=UTF-8")): Unit
          case None =>
            exception.sendResponseHeaders(404, -1)
          }
        }
      }.left.foreach(reportThrown(exception, _)) finally exception.close()
    }
  })

  private def reportThrown(exception: HttpExchange, t: Throwable): Unit = {
    // A THROWING ROUTE USED TO LEAVE NO TRACE AT ALL, AND THAT COST HOURS.
    // Without this, the exception propagates into `com.sun.net.httpserver`,
    // which closes the connection with no headers written and logs the
    // throwable to a JUL logger that is off by default. What the other side
    // sees is `net::ERR_EMPTY_RESPONSE` (Playwright) or NSURLError -1011
    // (the iOS harness), on EVERY route at once, while the fixture server's
    // own log says "listening" and nothing else — so the whole browser and
    // mobile suite goes red pointing at a server that looks healthy. Hit on
    // 2026-08-30. The stack trace goes to stderr, which CI already uploads
    // as the `fixture-server-log-*` artifact.
    // Caught whatever it is, a fatal error too (`AnyThrowable.captured`): a LinkageError off a stale class is
    // just the kind that leaves no trace.
    System.err.println(s"[TestHttpServer] route ${exception.getRequestURI} threw:")
    t.printStackTrace()
    // Best-effort: if headers are already sent this throws in turn, and
    // the client gets the truncated body it was always going to get. The
    // trace above is the part that matters.
    try exception.sendResponseHeaders(500, -1) catch { case NonFatal(_) => () }
  }

  /** An asset file under `/assets/` from disk (or the build's generated copy), typed by its extension; 404 when there is none. */
  private def serveAsset(exchange: HttpExchange, path: String): Unit = {
    val rel  = path.stripPrefix("/assets/")
    val file = AssetsDirectory.resolve(rel).toAbsolutePath
    // Guard against `../` traversal — only serve files under the
    // assets directory (resolve + startsWith).
    val publicRoot = AssetsDirectory.toAbsolutePath
    // An asset the build generates (the shared scripts' bundle, `project/JsBundle.scala`) has no
    // source file: PageTest's resources carry the build's copy (`generated-assets/`, build.sbt).
    val content: Option[Array[Byte]] =
      if !file.startsWith(publicRoot) || rel.contains("..") then None
      else if Files.exists(file) then Some(Files.readAllBytes(file))
      else Option(ownerLoader.getResourceAsStream(s"generated-assets/$rel")).map(in => try in.readAllBytes() finally in.close())
    if content.isEmpty then {
      exchange.sendResponseHeaders(404, -1)
    } else {
      val bytes = content.get
      val ct = if path.endsWith(".css") then  "text/css; charset=UTF-8"
               else if path.endsWith(".js") then  "application/javascript; charset=UTF-8"
               // Images need their real type: an <img> pointed at one of
               // these is how the img-tracker's direct-origin probe is
               // exercised, and Chrome refuses an SVG served as
               // octet-stream outright.
               else if path.endsWith(".png") then "image/png"
               else if path.endsWith(".svg") then "image/svg+xml"
               else if path.endsWith(".webp") then "image/webp"
               else if path.endsWith(".jpg") || path.endsWith(".jpeg") then "image/jpeg"
               else "application/octet-stream"
      TestHttpServer.respond(exchange, 200, bytes, Some(ct)): Unit
    }
  }

  private val pool = Option.when(concurrent)(java.util.concurrent.Executors.newCachedThreadPool())
  pool.foreach(server.setExecutor)
  server.start()

  val port: Int = server.getAddress.getPort
  val baseUrl: String = s"http://127.0.0.1:$port"

  override def close(): Unit = { server.stop(0); pool.foreach(_.shutdownNow()) }
}

object TestHttpServer {

  /** THE ONE RESPONSE WRITER of a served route: `headers`, then `contentType` when there is a body, the status and the body, and the
   *  exchange's stream closed. An empty body (or a 304, which carries none) sends no body at all, as HTTP says. Returns true, so a
   *  `dynamicRoute` can end on it. */
  def respond(exchange: HttpExchange, status: Int, body: Array[Byte], contentType: Option[String],
              headers: Seq[(String, String)] = Nil): Boolean = {
    headers.foreach { case (name, value) => exchange.getResponseHeaders.add(name, value) }
    if status == 304 || body.isEmpty then exchange.sendResponseHeaders(status, -1)
    else {
      contentType.foreach(exchange.getResponseHeaders.add("Content-Type", _))
      exchange.sendResponseHeaders(status, body.length.toLong)
      val os = exchange.getResponseBody
      try os.write(body) finally os.close()
    }
    true
  }

  /** A controller's answer as the app would send it: its status, its own headers and its own content type (UTF-8). */
  def respondWith(exchange: HttpExchange, result: Future[Result]): Boolean =
    respond(exchange, status(result), contentAsBytes(result).toArray, contentType(result).map(ct => s"$ct; charset=UTF-8"),
      headers(result).toSeq)
}
