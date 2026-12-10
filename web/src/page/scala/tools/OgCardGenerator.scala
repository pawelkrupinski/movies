package tools

import models.{CitySlug, Country}
import play.api.libs.json.Json
import settings.{CdpBrowserBinary, HarnessConfiguration, ProcessConfiguration}

import java.awt.{Color, RenderingHints}
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.nio.file.Files
import java.util.Base64
import javax.imageio.stream.MemoryCacheImageOutputStream
import javax.imageio.{IIOImage, ImageIO, ImageWriteParam}
import scala.util.control.NonFatal

/**
 * Regenerates a country's LANDING Open Graph card — `og-home.jpg` for Poland,
 * `og-home-{code}.jpg` elsewhere, under `web/src/main/assets/img/` — the
 * 1200×630 preview Facebook / Messenger / X / Slack render when the `/` page is
 * shared, and what a city with no card of its own yet falls back to. Run by
 * hand when a country is added or the brand changes. (The CITY cards are the
 * worker's, rendered weekly from data: `services.sharecards.CityCardService`.)
 *
 * The card is the REAL repertoire page of the country's primary city (its first
 * [[Country.cities]], or `KINOWO_OG_HOME_CITY`; a live desktop screenshot, with
 * all dates shown so the poster grid is full even at night) under a left-side
 * dark gradient carrying the deployment's wordmark (Kinowo / Showtimes) and the
 * IMDb·Metacritic·RT(·Filmweb) pills. Everything language- and brand-specific is
 * read from `KINOWO_COUNTRY` (`settings.ProcessConfiguration.country`): the
 * brand, the display host, the tagline language, and whether the Filmweb pill
 * shows (Poland only).
 *
 * Pipeline (one headless Chrome over CDP, a fresh tab each step):
 *   1. open the live `/{slug}/`, run `pickDay('anytime')`, screenshot the
 *      desktop viewport at 2× → the background.
 *   2. open a card HTML (the screenshot embedded as a data: URI + the
 *      overlay) at 3× → the composed card.
 *   3. downscale 3×→1× with bicubic supersampling (smooth text) → write JPEG.
 *
 * Run (from the repo root):
 *   KINOWO_COUNTRY=uk sbt 'web/PageTest/runMain tools.OgCardGenerator'
 *
 * Env: `KINOWO_COUNTRY` (default `pl`) — which country's brand/language/base
 * URL to render; `KINOWO_OG_BASE` (default: that country's own base URL, which
 * for a country sharing the brand domain carries its path prefix) — the site to
 * screenshot; `KINOWO_OG_OUT` (default `web/src/main/assets/img`) — output dir;
 * `KINOWO_OG_HOME_CITY` — override the city screenshotted for the `home` card.
 * Chrome is located via `Chrome.findExecutable()` (same `CDP_BROWSER_BIN`
 * override the page tests use). Each card takes well under a minute.
 *
 * `DECODO_PROXY_USER` / `DECODO_PROXY_PASS` (same secrets the worker's Decodo
 * residential proxy already uses, see [[reference_decodo_isp_proxy]]), when
 * BOTH non-blank, route every screenshot request through
 * `KINOWO_OG_PROXY_HOST`/`KINOWO_OG_PROXY_PORT` (default `isp.decodo.com` on
 * a residential port) instead of this machine's own egress — needed because
 * GitHub Actions' datacenter IP ranges are Cloudflare Bot-Fight-Mode material
 * on both `kinowo.net` and `showtimes.cc` (2026-09-15: confirmed via
 * `loadFailureDiagnostic` catching the challenge page, then `fight_mode: true`
 * on both zones via the Cloudflare API — a setting with NO custom-rule skip).
 * Proxy absent wherever those two secrets aren't set (local/dev default).
 *
 * Chrome is also started with `spoofHeadlessUserAgent = true` (see
 * `Chrome.tryStart`) — a SEPARATE Cloudflare rule added 2026-09-16 (site-wide
 * on both zones, challenges any self-identifying headless UA) started
 * challenging this generator's own `--headless` Chrome too, independent of
 * the proxy/IP-reputation problem above: confirmed 2026-09-18, every leg
 * failed instantly on the challenge page while a bare `curl` with a normal
 * UA through the same proxy got a clean 200.
 */
object OgCardGenerator {

  private val Width  = 1200
  private val Height = 630
  private val Scale  = 3 // render the card at 3× then supersample down for smooth text
  private val JpegQuality = 0.85f
  private val ScreenshotScale = 2 // the background screenshot's device scale

  /** A residential (not M247 datacenter) Decodo port — see
   *  `worker/src/main/resources/residential-proxy.properties` — unless
   *  `KINOWO_OG_PROXY_PORT` names another. */
  private def proxyPort(harness: HarnessConfiguration): Int =
    harness.ogCardProxyPort.fold(10002)(_.value)

  /** The proxy for `port`, or `None` to use this machine's own egress. Needs
   *  BOTH credentials NON-BLANK, not merely present: GitHub Actions renders an
   *  unset `${{ secrets.X }}` as an empty string, so a presence check would
   *  launch Chrome against the proxy with empty credentials and fail every card
   *  on a 407 instead of falling back as documented above. */
  private[tools] def proxyConfigFor(port: Int, configuration: ProcessConfiguration): Option[Chrome.ProxyConfig] =
    for {
      user <- configuration.proxyUser
      pass <- configuration.proxyPassword
    } yield Chrome.ProxyConfig(
      host = new HarnessConfiguration(configuration.env).ogCardProxyHost.value,
      port = port,
      user = user.value,
      pass = pass.value
    )

  private def startChromeOrExit(browser: Option[CdpBrowserBinary], proxy: Option[Chrome.ProxyConfig]): Chrome =
    Chrome.tryStart(browser, proxy = proxy, spoofHeadlessUserAgent = true).getOrElse {
      System.err.println("No Chrome/Chromium found (set CDP_BROWSER_BIN). Aborting.")
      sys.exit(1)
    }

  def main(args: Array[String]): Unit = {
    val configuration = ProcessConfiguration.resolve()
    val harness       = new HarnessConfiguration(configuration.env)
    val country = configuration.country
    val baseUrl = harness.ogCardBaseUrl.fold(country.ogOrigin)(_.value).stripSuffix("/")
    val outDir  = harness.ogCardOutputDirectory.value
    Files.createDirectories(outDir)

    val city = harness.ogCardHomeCity.flatMap(slug => country.bySlug.get(CitySlug(slug.value)))
      .orElse(country.cities.headOption)
      .getOrElse { System.err.println(s"Country ${country.code} has no cities to screenshot for the home card."); sys.exit(1) }
    val chrome = startChromeOrExit(harness.cdpBrowserBinary, proxyConfigFor(proxyPort(harness), configuration))
    val written =
      try writeCard(chrome, country, s"$baseUrl/${city.slug}/", homeTagline(country), outDir.resolve(country.homeOgImage), "home")
      finally chrome.close()
    if (!written) sys.exit(1)
  }

  /** Screenshot `screenshotUrl`, compose the card for `country` with `tagline`,
   *  and write it to `out`. Retries transient load failures (the offline dino
   *  page, a momentary 5xx / rate-limit) before giving up; a genuine failure
   *  after `Attempts` tries leaves any prior card on disk untouched — never
   *  overwritten with a broken render. Returns whether a card was written. */
  private def writeCard(chrome: Chrome, country: Country, screenshotUrl: String, tagline: String, out: java.nio.file.Path, label: String): Boolean = {
    val t0 = tools.Stopwatch.start()
    val Attempts = 3
    var attempt  = 0
    while (attempt < Attempts) {
      attempt += 1
      try {
        val bg   = screenshotCity(chrome, screenshotUrl)
        val card = renderCard(chrome, bg, tagline, country)
        Files.write(out, downscale(card))
        println(f"✓ $label%-20s ${t0.seconds}%4.1fs  $out")
        return true
      } catch {
        case NonFatal(e) =>
          if (attempt < Attempts) {
            System.err.println(s"… $label: ${e.getMessage} (attempt $attempt/$Attempts, retrying)")
            Thread.sleep(1500)
          } else System.err.println(s"✗ $label: ${e.getMessage} (gave up after $Attempts attempts)")
      }
    }
    false
  }

  /** The `/` home-card tagline for a deployment's language — the line under the
   *  wordmark on `og-home{-code}.jpg`. Mirrors each `messages` bundle's
   *  `landing.title` suffix; kept here because this dev tool has no Play i18n
   *  wired. */
  private[tools] def homeTagline(country: Country): String = country.language.getLanguage match {
    case "pl" => "Repertuar kin w Twoim mieście"
    case "de" => "Kinoprogramm in deiner Stadt"
    case "es" => "Cartelera de cine en tu ciudad"
    case _    => "Cinema listings in your city"
  }

  /** JS predicate: the repertoire page's inline JS ran. `pickDay` is defined
   *  on every successful render (empty repertoire or not), so it doubles as a
   *  "the site actually loaded" probe — false on Chrome's offline error page,
   *  a 5xx body, or any non-repertoire response that still reaches readyState
   *  `complete`. */
  private[tools] val RepertoireLoadedJs: String = "typeof pickDay==='function'"

  /** How long [[screenshotCity]] gives the in-viewport posters to load, and
   *  again to decode, before failing the attempt. */
  private val PostersTimeoutMs = 20000

  /** JS predicate: every poster `<img>` currently intersecting the viewport
   *  has either decoded (`complete` with a non-zero natural size) or been
   *  hidden by its `onerror` fallback chain (the "Brak plakatu" placeholder
   *  took over). The screenshot waits on this instead of a fixed sleep: the
   *  proxied poster `<img>`s are `loading="lazy"` and decode at variable
   *  speed, so a fixed wait raced the decode and left whichever cities were
   *  slow with blank posters on their card. Only viewport-intersecting
   *  posters matter — that's all the screenshot captures — so lazy posters
   *  below the fold are excluded (they never load and would hang the poll). */
  private[tools] val PostersReadyJs: String = "__ogCard.postersReady()"

  /** JS promise resolving `true` once every in-viewport poster's decode has
   *  finished and two more frames have painted, or `false` after `timeoutMs`.
   *
   *  [[PostersReadyJs]] alone is not enough: the posters are
   *  `decoding="async"`, so an `<img>` reports `complete` with a non-zero
   *  `naturalWidth` before its pixels reach the screen. og-alamosa.jpg (PR
   *  #216) passed that check in 2.4s and was screenshotted with one poster
   *  half-painted and three blank. `img.decode()` resolves only once the
   *  image can be painted. A rejected decode is a broken image, which the
   *  page's `onerror` chain hides, so it counts as done. */
  private[tools] def postersPaintedJs(timeoutMs: Int): String = s"__ogCard.postersPainted($timeoutMs)"

  /** An in-viewport poster's on-screen box (CSS pixels) and the background
   *  colour its empty box shows until the image paints. */
  private[tools] final case class PosterBox(x: Int, y: Int, width: Int, height: Int, background: Color)

  /** JS: the [[PosterBox]]es of every visible in-viewport poster, as
   *  `[x, y, width, height, r, g, b]` rows, clipped to the viewport. The
   *  background is the nearest ancestor's non-transparent one (`.poster-wrap`'s
   *  `#2a2a3e` on the real page); a poster with none is skipped, as there is
   *  nothing to tell an unpainted box apart from. */
  private[tools] val PosterBoxesJs: String = "__ogCard.posterBoxes()"

  /** The `boxes` whose pixels in `screenshot` (taken at `deviceScale`) are
   *  still mostly their own empty background: never painted, or painted only
   *  in a top band. Checked on the screenshot itself because the in-page
   *  signals all passed for PR #217's blank Tarnów / Tauberbischofsheim /
   *  Westerland cards: the images had loaded and decoded, but their pixels
   *  had not reached the frame Chrome captured. Samples a grid inside each
   *  box. A poster that really is more than half that exact navy would be
   *  flagged too, which only costs a retry. */
  private[tools] def unpaintedPosters(screenshot: BufferedImage, boxes: Seq[PosterBox], deviceScale: Int): Seq[PosterBox] = {
    val Grid = 12
    def matchesBackground(rgb: Int, background: Color): Boolean = {
      val pixel = new Color(rgb)
      math.abs(pixel.getRed - background.getRed) <= BackgroundTolerance &&
        math.abs(pixel.getGreen - background.getGreen) <= BackgroundTolerance &&
        math.abs(pixel.getBlue - background.getBlue) <= BackgroundTolerance
    }
    boxes.filter { box =>
      val samples = for {
        row    <- 0 until Grid
        column <- 0 until Grid
        px = ((box.x + box.width * (column + 0.5) / Grid) * deviceScale).toInt
        py = ((box.y + box.height * (row + 0.5) / Grid) * deviceScale).toInt
        if px < screenshot.getWidth && py < screenshot.getHeight
      } yield matchesBackground(screenshot.getRGB(px, py), box.background)
      samples.nonEmpty && samples.count(identity) > samples.size * MaxBackgroundShare
    }
  }

  private val BackgroundTolerance = 6
  private val MaxBackgroundShare  = 0.4

  /** Click the area-picker's "Show listings" button if the modal is showing, so
   *  a split city's card (London) captures the poster grid instead of the
   *  "Choose your areas" overlay. `js/shared/` builds the picker as
   *  `#area-picker-overlay` with a single (idless) `<button>` that, on click,
   *  applies the checked areas (all, by default) and removes the overlay. Guarded
   *  by `if(b)`, so it's a harmless no-op on the flat cities that never render a
   *  picker. */
  private[tools] val DismissAreaPickerJs: String = "__ogCard.dismissAreaPicker()"

  /** The page script ([[PageScripts]]) behind the `__ogCard` calls above; every
   *  page they run on needs it installed first. */
  private[tools] val PageScript = "og-card/og-card.js"

  /** What did Chrome actually land on, when [[RepertoireLoadedJs]] never
   *  became true? Distinguishes a DNS/connection failure (Chrome's own error
   *  page: empty title, a `chrome-error://` URL) from a real HTTP error page
   *  (title/URL/markup from the app or an intervening WAF/challenge page)
   *  from a same-origin-but-broken render — the three failure shapes that all
   *  looked identical as the bare "no pickDay" message. Best-effort: a page so
   *  broken it can't even run this eval reports that instead of throwing. */
  private[tools] def loadFailureDiagnostic(page: CdpPage): String =
    try {
      val href  = page.evalString("location.href")
      val title = page.evalString("document.title")
      val body  = page.evalString("document.body ? document.body.innerText.slice(0,200) : '(no body)'")
      s"href=$href title=$title body=${body.replaceAll("\\s+", " ")}"
    } catch { case NonFatal(_) => "diagnostic eval itself failed" }

  /** Screenshot the live city page at desktop 2×, with every date shown so the
   *  grid is populated regardless of the hour. Returns Base64 PNG bytes.
   *
   *  The server always renders the deployment's own default language (no
   *  Accept-Language/cookie resolution, and `i18n.js`'s boot no longer sniffs
   *  `navigator.languages` either), so the screenshot always matches the
   *  deployment's language regardless of the machine/Chrome-locale driving
   *  this generator.
   *
   *  Throws when the page didn't actually load (Chrome's offline error page, a
   *  5xx, prod rate-limiting): such a navigation still reaches readyState
   *  `complete`, so without this guard we'd screenshot the dino error page and
   *  emit a blank card. `pickDay` is defined inline on every repertoire render
   *  — empty repertoire or not — so its absence means the site never loaded.
   *  The caller treats the throw as a skip + retry rather than overwriting a
   *  previously-good card with garbage. Posters that haven't loaded,
   *  decoded, and shown up in the screenshot within `postersTimeoutMs`
   *  throw the same way. */
  private[tools] def screenshotCity(chrome: Chrome, url: String, postersTimeoutMs: Int = PostersTimeoutMs): String =
    chrome.openPage(url) { page =>
      page.useScript(PageScript)
      setMetrics(page, 1180, 760, ScreenshotScale)
      // On desktop, pickDay slides the day track over to an off-screen copy of
      // the target day's grid. Every poster check below that ran during the
      // slide looked at the wrong posters and passed; the lazy posters only
      // started loading as they slid into view, and the blank cards of PRs
      // #216 / #217 were screenshotted that way. Under reduced motion the page
      // commits the day in place (`day-carousel.js` runSlide).
      page.send("Emulation.setEmulatedMedia", Json.obj(
        "features" -> Json.arr(Json.obj("name" -> "prefers-reduced-motion", "value" -> "reduce"))))
      try page.waitFor(RepertoireLoadedJs, timeoutMs = 4000, pollMs = 100)
      catch {
        case NonFatal(_) =>
          throw new RuntimeException(s"repertoire page did not load (no pickDay) [${loadFailureDiagnostic(page)}]")
      }
      // A city split into cinema areas (e.g. London) opens the "Choose your
      // areas" picker over the grid on first load; dismiss it (accepting the
      // all-areas default) so the card shows posters, not the modal. A no-op
      // on the flat cities that have no picker.
      try page.eval(DismissAreaPickerJs)
      catch { case NonFatal(_) => () }
      // The date tabs are JS-only (`pickDay`); "anytime" shows all upcoming
      // days so a late-night "Dziś" empty view doesn't yield an empty card.
      try page.eval("pickDay('anytime')")
      catch { case NonFatal(_) => () }
      // Wait for the in-viewport posters to load (see PostersReadyJs), then
      // for their async decode to reach the screen (see postersPaintedJs).
      // Capped so a genuinely broken poster can't hang the run. The cap was
      // 8000ms before the generator went through the Decodo proxy (2026-09-15);
      // the blank posters that followed were CdpPage's WebSocket send race
      // (fixed by sendLock in fdb7299de), not a slow decode, so 20000ms is
      // defense-in-depth for the slow tail. The poll returns as soon as the
      // posters ARE ready, so the cap only costs time on that tail.
      //
      // Running out either cap FAILS the attempt rather than screenshotting
      // half-loaded posters: writeCard retries in a fresh tab, and if every
      // attempt fails it keeps the previous card.
      try page.waitFor(PostersReadyJs, timeoutMs = postersTimeoutMs, pollMs = 150)
      catch {
        case NonFatal(_) =>
          throw new RuntimeException(s"posters did not load within ${postersTimeoutMs}ms")
      }
      if (!page.evalBool(postersPaintedJs(postersTimeoutMs)))
        throw new RuntimeException(s"posters did not decode within ${postersTimeoutMs}ms")
      screenshotOncePainted(page, postersTimeoutMs)
    }

  /** Screenshot until no poster box in it is still blank (see
   *  [[unpaintedPosters]]), re-shooting about once a second within
   *  `postersTimeoutMs`, and throw if the posters never show up — writeCard
   *  then retries in a fresh tab. */
  private def screenshotOncePainted(page: CdpPage, postersTimeoutMs: Int): String = {
    val shots = math.max(2, postersTimeoutMs / 1000)
    var blank = ""
    (1 to shots).iterator.map { shot =>
      Thread.sleep(if (shot == 1) 400 else 1000) // layout + paint settle
      // Read per shot, alongside the screenshot it is checked against: boxes
      // read once would go stale if the layout moved in between.
      val boxes = posterBoxes(page)
      val png   = page.screenshot()
      val unpainted = unpaintedPosters(ImageIO.read(new ByteArrayInputStream(Base64.getDecoder.decode(png))), boxes, ScreenshotScale)
      blank = s"${unpainted.size} of ${boxes.size}"
      (png, unpainted.isEmpty)
    }.collectFirst { case (png, true) => png }
      .getOrElse(throw new RuntimeException(s"$blank posters still blank in the screenshot after $shots tries"))
  }

  private def posterBoxes(page: CdpPage): Seq[PosterBox] =
    page.eval(PosterBoxesJs).as[Seq[Seq[Int]]].map {
      case Seq(x, y, width, height, r, g, b) => PosterBox(x, y, width, height, new Color(r, g, b))
      case row                               => throw new RuntimeException(s"unexpected poster box $row")
    }

  /** Compose the card HTML (the screenshot as a full-bleed background + the
   *  left gradient, wordmark, city line and rating pills) and screenshot it at
   *  `Scale`×. Returns Base64 PNG bytes. */
  private def renderCard(chrome: Chrome, backgroundPng: String, cityLine: String, country: Country): String = {
    val html = cardHtml(backgroundPng, cityLine, country)
    val tmp  = TempDirectories.createFile("og-card-", ".html")
    Files.writeString(tmp, html)
    try chrome.openPage(tmp.toUri.toString) { page =>
      setMetrics(page, Width, Height, Scale)
      Thread.sleep(250) // fonts + layout settle
      page.screenshot()
    } finally Files.deleteIfExists(tmp)
  }

  /** Bicubic supersample the `Scale`× render down to the canonical 1200×630
   *  OG size — text stays smooth (the earlier 1× direct render pixelated) —
   *  and encode it as JPEG at [[JpegQuality]]. */
  private def downscale(pngBase64: String): Array[Byte] = {
    val src = ImageIO.read(new ByteArrayInputStream(Base64.getDecoder.decode(pngBase64)))
    val dst = new BufferedImage(Width, Height, BufferedImage.TYPE_INT_RGB)
    val g   = dst.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC)
    g.setRenderingHint(RenderingHints.KEY_RENDERING,     RenderingHints.VALUE_RENDER_QUALITY)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING,  RenderingHints.VALUE_ANTIALIAS_ON)
    g.drawImage(src, 0, 0, Width, Height, null)
    g.dispose()
    encodeJpeg(dst)
  }

  /** Encode the composed card as JPEG at [[JpegQuality]] rather than PNG.
   *
   *  The card is poster photography under a gradient — the case PNG is worst
   *  at. The same pixels cost ~810 KB as PNG and ~208 KB at q85, and every one
   *  of these is a file committed to the repository AND rewritten by every
   *  weekly refresh, so the 4× is paid per card per run. q85 is where the
   *  wordmark and the rating pills — thin light-on-dark text, the part JPEG
   *  ringing would show on first — still come back clean; below ~q75 the pill
   *  edges start to fringe.
   *
   *  `ImageIO.write(_, "jpg", _)` is not enough: it encodes at the writer's
   *  default quality with no way to state one, so the quality has to be set on
   *  an explicit write param. */
  private def encodeJpeg(image: BufferedImage): Array[Byte] = {
    val writer = ImageIO.getImageWritersByFormatName("jpeg").next()
    val params = writer.getDefaultWriteParam
    params.setCompressionMode(ImageWriteParam.MODE_EXPLICIT)
    params.setCompressionQuality(JpegQuality)
    val bytes  = new java.io.ByteArrayOutputStream()
    val stream = new MemoryCacheImageOutputStream(bytes)
    writer.setOutput(stream)
    try writer.write(null, new IIOImage(image, null, null), params)
    finally {
      stream.close()
      writer.dispose()
    }
    bytes.toByteArray
  }

  private def setMetrics(page: CdpPage, w: Int, h: Int, dpr: Int): Unit =
    page.send("Emulation.setDeviceMetricsOverride",
      Json.obj("width" -> w, "height" -> h, "deviceScaleFactor" -> dpr, "mobile" -> false))

  /** The card layout — kept byte-for-byte in sync with the `/` landing card:
   *  same gradient, wordmark, single white line and the page-accurate IMDb
   *  (yellow) · Metacritic (green) · RT (red) · Filmweb (orange) pills. The
   *  brand wordmark, display host and whether the Filmweb pill shows come from
   *  `country`; only the city line and background screenshot vary otherwise. */
  private def cardHtml(backgroundPng: String, cityLine: String, country: Country): String = {
    val urlText     = country.ogOrigin.stripPrefix("https://").stripPrefix("http://")
    val filmwebPill = if (country.filmwebEnabled) """<span class="r fw"><span class="lab">FW</span><span class="val">7.4</span></span>""" else ""
    s"""<!DOCTYPE html><html><head><meta charset="utf-8"><style>
       |*{margin:0;padding:0;box-sizing:border-box}
       |html,body{width:1200px;height:630px}
       |body{font-family:"Helvetica Neue",Arial,sans-serif;color:#fff;position:relative;overflow:hidden;background:#0d0d22;
       | -webkit-font-smoothing:antialiased;-moz-osx-font-smoothing:grayscale;text-rendering:geometricPrecision}
       |.hero{position:absolute;inset:0;background-image:url('data:image/png;base64,$backgroundPng');
       | background-repeat:no-repeat;background-size:cover;background-position:center top;filter:saturate(1.06)}
       |.shade{position:absolute;inset:0;background:linear-gradient(90deg,
       | rgba(13,13,34,.97) 0%,rgba(13,13,34,.92) 30%,rgba(13,13,34,.3) 64%,rgba(13,13,34,0) 100%)}
       |.left{position:absolute;left:84px;top:50%;transform:translateY(-50%);width:560px;z-index:3}
       |.clap{font-size:38px}
       |.brand{font-weight:800;font-size:86px;letter-spacing:-2px;line-height:1;color:#fff}
       |.tag{font-size:33px;line-height:1.3;color:#fff;font-weight:500;max-width:540px;margin-top:18px}
       |.tag b{color:#fff;font-weight:700}
       |.url{font-size:23px;color:#fff;font-weight:700;margin-top:28px;opacity:.95}
       |.ratings{display:flex;gap:9px;align-items:center;margin-top:30px;flex-wrap:wrap}
       |.r{display:inline-flex;align-items:stretch;border-radius:5px;overflow:hidden;font-size:25px;line-height:1.15;font-weight:600}
       |.r .lab{font-weight:700;padding:8px 10px;letter-spacing:.02em}
       |.r .val{background:#2a2a3e;padding:8px 11px}
       |.imdb .lab{background:#f5c518;color:#000}.imdb .val{color:#f5c518}
       |.fw .lab{background:#ff6c00;color:#fff}.fw .val{color:#ff9c4a}
       |.rt .lab{background:#fa320a;color:#fff}.rt .val{color:#ff7c5a}
       |.mc{background:#66cc66;color:#002200;font-weight:700;padding:8px 11px;border-radius:5px;font-size:25px;line-height:1.15}
       |</style></head><body>
       |<div class="hero"></div><div class="shade"></div>
       |<div class="left">
       |  <div class="clap">🎬</div>
       |  <div class="brand">${country.brandName}</div>
       |  <div class="tag">$cityLine</div>
       |  <div class="ratings">
       |    <span class="r imdb"><span class="lab">IMDb</span><span class="val">7.8</span></span>
       |    <span class="mc">81</span>
       |    <span class="r rt"><span class="lab">RT</span><span class="val">91%</span></span>
       |    $filmwebPill
       |  </div>
       |  <div class="url">$urlText</div>
       |</div>
       |</body></html>""".stripMargin
  }
}
