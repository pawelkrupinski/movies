package services.sharecards

import models.CardId

import java.awt.image.BufferedImage
import java.io.InputStream
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, Path}
import java.time.Duration
import java.util.Locale
import java.util.concurrent.TimeUnit
import javax.imageio.ImageIO

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.util.{Try, Using}

import play.api.Logging
import tools.{OgCardRenderer, PosterDecode, PosterDecodeGate, TlsTrust}

/** Smaller renditions of a poster URL to try before the original, where the source offers one —
 *  most posters then never reach a giant decode. Of the poster hosts in the corpus (fixture survey,
 *  2026-09-24) two serve arbitrary sizes on request: TMDB (`/t/p/<size>/`) and IMDb's Amazon CDN
 *  (`…@._V1_SX<width>.jpg`), whose ORIGINALS run to 6116×8974. The cinema hosts serve one file
 *  (several already a thumbnail: bilety24 `sf_api_thumb_400`, Drupal/WordPress derivatives). A slot
 *  is 420×630, so a 780-wide copy covers it at better than 1.5×; 500 wide is the next-smaller try. */
object PosterRendition {
  private val TmdbSized = """(https?://image\.tmdb\.org/t/p/)(original|w\d+)(/.+)""".r
  private val Amazon    = """(https?://m\.media-amazon\.com/images/M/[^@]+@)\._V1_[^/]*\.jpg""".r

  /** True for a poster on a source that serves arbitrary sizes. */
  def resizable(url: String): Boolean = url match {
    case TmdbSized(_, _, _) | Amazon(_) => true
    case _                              => false
  }

  /** The URLs to fetch for `url`, cheapest first, ending with `url` itself. */
  def candidates(url: String): Seq[String] = url match {
    // The size group is mandatory in `TmdbSized`, never null.
    case TmdbSized(prefix, size, path) if size.nn == "original" || size.nn.drop(1).toIntOption.exists(_ > 780) =>
      Seq(s"${prefix}w780$path", s"${prefix}w500$path", url)
    case Amazon(prefix) => (Seq(s"$prefix._V1_SX780.jpg", s"$prefix._V1_SX500.jpg") :+ url).distinct
    case _              => Seq(url)
  }
}

/** Why a poster could not be had — the bounded `reason` label on
 *  `kinowo_worker_share_cards_poster_fetch_total{result="failed"}`. */
object PosterFailure {
  val Http4xx = "http_4xx"; val Http5xx = "http_5xx"; val HttpOther = "http_other"
  val Timeout = "timeout"; val Network = "network"; val TooLarge = "too_large"; val EmptyBody = "empty_body"
  /** Neither vips nor the JDK could read it (corrupt, or no image format either knows). */
  val DecodeError = "decode_error"
  /** The vips child hit its memory cap (or could not set it). */
  val VipsCap = "vips_cap"
  /** A progressive JPEG whose header says its decode cannot fit the cap — refused unspawned. */
  val ProgressiveEstimate = "progressive_estimate"
  /** Shrunk, but the slot could not be encoded for the cache, or something threw on the way. */
  val EncodeError = "encode_error"
  val all: Seq[String] = Seq(Http4xx, Http5xx, HttpOther, Timeout, Network, TooLarge, EmptyBody, DecodeError, VipsCap,
    ProgressiveEstimate, EncodeError)
  /** The reason label of a fetch that worked. */
  val None = "none"

  /** The reason label of a fetch the origin answered with non-2xx `status`. */
  def forStatus(status: Int): String = status / 100 match {
    case 4 => Http4xx
    case 5 => Http5xx
    case _ => HttpOther
  }
}

/** Downloads a poster to a temp file — never into the heap as a whole. */
trait PosterDownload {
  /** The poster at `url` in a temp file the caller deletes, or the [[PosterFailure]] why not. Never throws. */
  def fetch(url: String): Either[String, Path]
}

object PosterDownload {
  /** `byHost`'s download for a URL on one of its hosts or a subdomain of one, `direct` for any other. A site's posters
   *  sit on hosts its scrapes never read: biletyna.pl's venue iframes (`iframe22.biletyna.pl`, `iframe639.biletyna.pl`)
   *  serve their posters off their own subdomain, which went direct and was refused like the site's pages. The most
   *  specific host wins. */
  def routed(direct: PosterDownload, byHost: Map[String, PosterDownload]): PosterDownload = new PosterDownload {
    def fetch(url: String): Either[String, Path] =
      tools.UrlHost.of(url)
        .flatMap(host => Iterator.iterate(host)(_.dropWhile(_ != '.').drop(1)).takeWhile(_.contains('.')).flatMap(byHost.get).nextOption())
        .getOrElse(direct).fetch(url)
  }
}

/** [[PosterDownload]] through a scraper egress — the residential-proxy chain a Cloudflare-blocked
 *  site's scrapes use — for that site's posters. The chain hands back the whole body, so the cap
 *  is checked once it has arrived; a poster is fetched once and then cached, so the proxy (Zyte
 *  only when the proxy fails) sees one request per film. */
class EgressPosterDownload(http: tools.HttpFetch, maxBytes: Long = PosterPipeline.MaxDownloadBytes) extends PosterDownload {
  def fetch(url: String): Either[String, Path] =
    try {
      val bytes = http.getBytes(url)
      if bytes.isEmpty then Left(PosterFailure.EmptyBody)
      else if bytes.length > maxBytes then Left(PosterFailure.TooLarge)
      else Right(Files.write(Files.createTempFile("poster-", ".img"), bytes))
    } catch {
      case e: tools.HttpStatusException => Left(PosterFailure.forStatus(e.code))
      case _: java.net.http.HttpTimeoutException => Left(PosterFailure.Timeout)
      case _: Exception                          => Left(PosterFailure.Network)
    }
}

/** [[PosterDownload]] for a PAID route that remembers each failed poster for a while and answers
 *  it from the memory, without the request: a Multikino poster that 403s through the residential
 *  proxy fell back to Zyte (then the proxy's paid fallback, billed per request), and the daily posterless backfill asked for the
 *  same dead poster every day. A refusal (4xx) is remembered for [[RememberedFailurePosterDownload.RefusedFor]],
 *  any other failure for [[RememberedFailurePosterDownload.FailedFor]]; a success forgets it.
 *
 *  The memory is one empty file per failed URL in `dir` (named by the URL's hash, its reason in
 *  the name, its age the file's modified time), so a restart does not forget it and every replica
 *  of the country shares it. An expired entry is removed when next read. */
class RememberedFailurePosterDownload(delegate: PosterDownload, dir: Path, clock: java.time.Clock) extends PosterDownload with Logging {
  import RememberedFailurePosterDownload.*

  // A memory that cannot be READ is not "nothing remembered": asking the paid route on the
  // strength of it is the cost this class exists to cap. The poster fails this time instead.
  def fetch(url: String): Either[String, Path] =
    Try(remembered(url)).toEither match {
      case Left(_)             => Left(PosterFailure.Network)
      case Right(Some(reason)) => Left(reason)
      case Right(None)         =>
        val result = delegate.fetch(url)
        result match {
          case Left(reason) => remember(url, reason)
          case Right(_)     => forget(url)
        }
        result
    }

  private def entries(url: String): Seq[Path] = {
    import scala.jdk.CollectionConverters.*
    val prefix = tools.Digest.sha256Hex(url).take(16) + "."
    if !Files.isDirectory(dir) then Nil   // nothing ever failed here
    else Using.resource(Files.list(dir))(_.iterator.asScala.filter(_.getFileName.toString.startsWith(prefix)).toList)
  }

  private def remembered(url: String): Option[String] =
    entries(url).flatMap { entry =>
      val reason = entry.getFileName.toString.dropWhile(_ != '.').drop(1)
      val alive  = tools.FileRead.of(Files.getLastModifiedTime(entry).toInstant)
        .exists(at => clock.instant().isBefore(at.plusMillis(forReason(reason).toMillis)))
      if !alive then remove(entry)
      Option.when(alive)(reason)
    }.headOption

  // A failure not remembered is asked of the paid route again on the next try: the cost this class caps, so an ERROR.
  private def remember(url: String, reason: String): Unit = Try {
    forget(url)
    Files.createDirectories(dir)
    val entry = dir.resolve(s"${tools.Digest.sha256Hex(url).take(16)}.$reason")
    Files.write(entry, Array.emptyByteArray)
    Files.setLastModifiedTime(entry, java.nio.file.attribute.FileTime.from(clock.instant()))
  }.failed.foreach(e => logger.error(s"Poster failure memory: $url ($reason) not remembered in $dir, the paid route will be asked again: $e"))

  private def forget(url: String): Unit = entries(url).foreach(remove)

  // An entry left behind is tried again at the next read of its URL (an expired one still reads as expired), so a WARN.
  private def remove(entry: Path): Unit =
    Try(Files.deleteIfExists(entry)).failed.foreach(e => logger.warn(s"Poster failure memory: $entry not removed: $e"))
}

object RememberedFailurePosterDownload {
  /** A poster the origin refused: it will not start working tomorrow. */
  val RefusedFor: FiniteDuration = 14.days
  /** Any other failure (a timeout, a 5xx, the proxy): long enough that the daily backfill skips it. */
  val FailedFor: FiniteDuration  = 3.days

  private def forReason(reason: String): FiniteDuration = if reason == PosterFailure.Http4xx then RefusedFor else FailedFor
}

/** [[PosterDownload]] over the JDK client: a generous connect budget (some cinema origins take
 *  ~6-7s to a cold TLS connect, past the scrapers' tight 5s), a bounded request time, and a byte
 *  cap enforced while streaming, so a multi-hundred-megabyte "poster" is abandoned at the cap
 *  rather than written out. */
class HttpPosterDownload(maxBytes: Long = PosterPipeline.MaxDownloadBytes,
                         timeout: Duration = HttpPosterDownload.DefaultDownloadTimeout,
                         tls: javax.net.ssl.SSLContext = TlsTrust.newContext()) extends PosterDownload with Logging {
  private val ConnectTimeout = Duration.ofSeconds(15)
  private val client = HttpClient.newBuilder()
    .version(HttpClient.Version.HTTP_1_1)
    .followRedirects(HttpClient.Redirect.NORMAL)
    .connectTimeout(ConnectTimeout)
    .sslContext(tls)
    .build()

  def fetch(url: String): Either[String, Path] =
    try {
      val uri = URI.create(url)
      // The poster's own origin as the Referer, as a browser on the cinema's site would send:
      // hotlink rules refuse a request without one (biletyna.pl: 403 with none, 200 with any).
      val request = HttpRequest.newBuilder().uri(uri).timeout(timeout)
        .header("User-Agent", "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36")
        .header("Referer", s"${uri.getScheme}://${uri.getRawAuthority}/")
        .GET().build()
      val response = client.send(request, HttpResponse.BodyHandlers.ofInputStream())
      Using.resource(response.body()) { body =>
        if response.statusCode() / 100 == 2 then copyCapped(body)
        else Left(PosterFailure.forStatus(response.statusCode()))
      }
    } catch {
      case _: java.net.http.HttpTimeoutException => Left(PosterFailure.Timeout)
      case _: Exception                          => Left(PosterFailure.Network)
    }

  /** Stream `in` into a temp file, abandoning it past `maxBytes`. */
  private[sharecards] def copyCapped(in: InputStream): Either[String, Path] = {
    val file   = Files.createTempFile("poster-", ".img")
    val copied = Try {
      Using.resource(Files.newOutputStream(file)) { out =>
        val buffer = new Array[Byte](64 * 1024)
        var total  = 0L
        var read   = in.read(buffer)
        while read >= 0 && total <= maxBytes do {
          total += read
          if total <= maxBytes then out.write(buffer, 0, read)
          read = in.read(buffer)
        }
        total
      }
    }
    val kept = PosterPipeline.copyKept(copied, maxBytes)
    if kept.isLeft then { val _ = Files.deleteIfExists(file) }
    kept.map(_ => file)
  }
}

/** Turns a downloaded poster into the card's 420×630 poster slot. */
trait PosterShrinker {
  /** `file` decoded, cover-scaled and cropped to the slot, or the [[PosterFailure]] why not. */
  def coverSlot(file: Path): Either[String, BufferedImage]
}

/**
 * libvips (`vips thumbnail`) in a memory-capped subprocess; the bounded JDK decode only where vips
 * is absent or cannot read the format at all.
 *
 * THE CHILD SHARES THE WORKER CONTAINER'S MEMORY CGROUP, whose JVM already sits at 700-850 MB of a
 * 960 MiB limit (PL/UK; ES 896 MiB). So a poster may cost the child at most [[PosterPipeline.decodeMemoryCapMbFrom]]
 * of address space (`ulimit -v`, one malloc arena, no core dump): an overrun kills the child —
 * libjpeg aborts "Insufficient memory" — and never the container. Measured in the worker image
 * (Debian libvips 8.18, 2026-09-24): a 780-wide TMDB poster needs ~160 MB of address space and ~45
 * MB resident; a 96-megapixel baseline JPEG 256 MB, a 96-megapixel progressive one more than 1.5 GB
 * (360 MB resident). Vips streams a baseline JPEG, but a PROGRESSIVE one holds every DCT
 * coefficient of the whole image to its last scan, so its header ([[JpegHeader.coefficientBytes]])
 * says in advance whether it can fit: over [[PosterPipeline.progressiveCoefficientBudget]] it is
 * refused without spawning anything, and the caller tries the next-smaller rendition. The cap is
 * 256 MB because ordinary posters are progressive at full chroma resolution: measured, a 2764×4096
 * 4:4:4 (68 MB of coefficients) fits 224 MB of address space at 108 MB resident, 3000×4500 4:4:4
 * (81 MB) fits 256 MB at 122 MB; 3500×5250 4:4:4 (110 MB) needs 320 MB — refused. At 192 MB the
 * first of those failed in prod.
 *
 * A cap-hit is NOT retried in the JVM: the JDK's decoder holds the same coefficient buffer, in
 * the worker's own native memory. The JDK decode (itself capped at [[PosterDecode.MaxPixels]])
 * runs only when vips is not installed or answers that the file is no image it knows.
 *
 * ONE SHRINK AT A TIME per process (`gate`): two capped children are 384 MB of address space
 * against at most ~110-260 MB of headroom on the small workers. The task framework has no
 * per-task-type concurrency limit, so the bound is this gate around the child only — a render's
 * download and composite still run four at once on the pool. The gate is per PROCESS because the
 * cgroup is: `WorkerMain` builds one and every country's wiring hands it to its shrinker. A shrinker
 * built without one gets a gate of its own.
 */
class VipsPosterShrinker(
  // The `vips` binary, if any — see [[VipsPosterShrinker.locate]]; None decodes on the JDK.
  binary:        Option[VipsPosterShrinker.Binary],
  memoryCap:     settings.PosterDecodeMemoryCap = VipsPosterShrinker.DefaultMemoryCap,
  timeout:       VipsPosterShrinker.Timeout     = VipsPosterShrinker.Timeout(VipsPosterShrinker.DefaultShrinkTimeout),
  val gate:      PosterDecodeGate = VipsPosterShrinker.newGate()
) extends PosterShrinker with Logging {

  def coverSlot(file: Path): Either[String, BufferedImage] =
    JpegHeader.read(file) match {
      case Some(header) if header.progressive && header.coefficientBytes > PosterPipeline.progressiveCoefficientBudget(memoryCap.megabytes) =>
        Left(PosterFailure.ProgressiveEstimate)
      case _ => gate.withPermit(binary.fold(javaDecode(file))(vips(_, file)))
    }

  private def vips(binary: VipsPosterShrinker.Binary, file: Path): Either[String, BufferedImage] = {
    val out = Files.createTempFile("poster-slot-", ".png")
    val log = Files.createTempFile("poster-vips-", ".log")
    try {
      // The cap FAILS CLOSED: a Linux shell that cannot set it runs no child. macOS never honours
      // `ulimit -v`, so a developer's machine runs uncapped (time limit and gate only).
      val script = s"""ulimit -c 0; ulimit -v ${memoryCap.megabytes * 1024} 2>/dev/null || [ "$$(uname)" = Darwin ] || exit 97; exec "$$0" thumbnail "$$1" "$$2" ${OgCardRenderer.PosterSlotWidth} --height ${OgCardRenderer.PosterSlotHeight} --crop centre"""
      val process = new ProcessBuilder("/bin/sh", "-c", script, binary.value, file.toString, out.toString)
        .redirectErrorStream(true).redirectOutput(log.toFile)
      process.environment().put("VIPS_CONCURRENCY", "1")
      process.environment().put("MALLOC_ARENA_MAX", "1")
      val child = process.start()
      if !child.waitFor(timeout.value.toMillis, TimeUnit.MILLISECONDS) then {
        child.destroyForcibly()
        Left(PosterFailure.Timeout)
      } else if child.exitValue() != 0 then {
        // vips reads JPEG, PNG, WebP, GIF, TIFF, HEIF: for any of those a failure is a real one (the
        // cap among them). Only a file none of those is goes to the JDK decoder.
        if VipsPosterShrinker.knownFormat(file) then Left(VipsPosterShrinker.failure(child.exitValue(), tools.FileRead.of(Files.readString(log)).getOrElse("")))
        else javaDecode(file)
      } else Option(ImageIO.read(out.toFile)).map(OgCardRenderer.coverSlot).toRight(PosterFailure.DecodeError)   // opaque RGB, whatever vips wrote
    } catch { case _: Exception => Left(PosterFailure.DecodeError) }
    finally { val _ = Files.deleteIfExists(out); val _ = Files.deleteIfExists(log) }
  }

  /** The bounded JDK decode (pixel cap + subsampled read). */
  private def javaDecode(file: Path): Either[String, BufferedImage] =
    tools.FileRead.of(PosterDecode.fromFile(file.toFile)).flatten.map(OgCardRenderer.coverSlot).toRight(PosterFailure.DecodeError)
}

object VipsPosterShrinker {
  private val DefaultShrinkTimeout = 30.seconds
  /** The decode's memory cap unless configured otherwise ([[PosterPipeline.DefaultDecodeMemoryCapMb]]). */
  val DefaultMemoryCap: settings.PosterDecodeMemoryCap = settings.PosterDecodeMemoryCap(PosterPipeline.DefaultDecodeMemoryCapMb)

  /** The image formats vips reads, told by the ASCII their files start with at an offset: PNG, GIF, TIFF (either
   *  byte order) and the ISO media formats (AVIF, HEIF). JPEG and WebP are told apart from these. */
  private[sharecards] val Signatures: Seq[(Int, String)] = Seq(1 -> "PNG", 0 -> "GIF8", 0 -> "II*", 0 -> "MM\u0000*", 4 -> "ftyp")
  /** The `vips` binary in the first of `searchPath`'s directories that has one — the
   *  process's PATH, which its root resolved (`ProcessConfiguration.executableSearchPath`). */
  def locate(searchPath: settings.ExecutableSearchPath): Option[Binary] =
    searchPath.value.iterator.map(_.resolve("vips")).find(Files.isExecutable).map(path => Binary(path.toString))

  /** The `vips` executable a shrink runs as a child process. */
  final case class Binary(value: String) extends AnyVal
  /** How long one vips child may run before it is killed and the shrink fails. */
  final case class Timeout(value: FiniteDuration) extends AnyVal

  /** Why a vips child for a known image format failed: the cap (the shell could not set it — exit
   *  97 — or libjpeg / glib ran out of memory, which aborts on a signal or says so), else the file. */
  private[sharecards] def failure(exit: Int, output: String): String =
    if exit == 97 || exit > 128 || output.toLowerCase(Locale.ROOT).contains("memory") then PosterFailure.VipsCap else PosterFailure.DecodeError

  /** One shrink at a time — see the class doc for why the process shares ONE of these. */
  def newGate(): PosterDecodeGate = new PosterDecodeGate(permits = 1)

  /** True when `file` starts like an image format vips reads. */
  private[sharecards] def knownFormat(file: Path): Boolean = tools.FileRead.of {
    val head = Using.resource(Files.newInputStream(file))(_.readNBytes(12))
    isJpeg(head) || (at(head, 0, "RIFF") && at(head, 8, "WEBP")) ||
      VipsPosterShrinker.Signatures.exists { case (offset, ascii) => at(head, offset, ascii) }
  }.exists(identity)

  private def isJpeg(head: Array[Byte]): Boolean = head.length >= 2 && (head(0) & 0xff) == 0xff && (head(1) & 0xff) == 0xd8

  private def at(head: Array[Byte], offset: Int, ascii: String): Boolean =
    head.length >= offset + ascii.length && new String(head.slice(offset, offset + ascii.length), "ISO-8859-1") == ascii
}

object PosterPipeline {
  /** 50 MB: several times any real poster (TMDB originals run to ~10 MB), small enough that a
   *  runaway body is abandoned before it matters. */
  val MaxDownloadBytes: Long = 50L * 1024 * 1024

  /** The vips child's address-space cap — see [[VipsPosterShrinker]] for the measurements. */
  val DefaultDecodeMemoryCapMb: Long = 256L

  /** The largest progressive JPEG coefficient buffer sent to vips: the cap less the ~170 MB of
   *  address space vips needs around the buffer (measured under a `ulimit -v`: 68 MB of coefficients
   *  fit 224 MB, 81 MB fit 256 MB, 110 MB needed 320 MB). 86 MB at the 256 MB cap: an 11 MP poster
   *  at 4:4:4 is 68 MB, a 2000×3000 4:2:0 one 18 MB; 96 megapixels is 290-580 MB. */
  def progressiveCoefficientBudget(memoryCapMb: Long): Long = (memoryCapMb - 170L).max(16L) * 1024 * 1024

  /** JPEG at 0.95 for the poster cache, not PNG: measured on two real 420×630 TMDB slots, PNG
   *  stored 520-620 KB each and q95 116-152 KB — at ~2,000 posters a country, PNG alone would
   *  fill the whole 1 GiB budget. At 0.95 the re-encode under the card's own 0.85 is invisible. */
  val PosterQuality = 0.95f

  /** What a capped copy of `copied` bytes (or the failure reading them) keeps: the file, or the [[PosterFailure]] why
   *  it is dropped. */
  private[sharecards] def copyKept(copied: Try[Long], maxBytes: Long): Either[String, Unit] = copied match {
    case scala.util.Success(total) if total > maxBytes => Left(PosterFailure.TooLarge)
    case scala.util.Success(0L)                        => Left(PosterFailure.EmptyBody)
    case scala.util.Success(_)                         => Right(())
    case scala.util.Failure(_)                         => Left(PosterFailure.Network)
  }

  /** `slot` as the poster cache stores it. */
  def encodePoster(slot: BufferedImage): Array[Byte] = OgCardRenderer.encodeAtQuality(slot, PosterQuality)
}

/**
 * A film card's poster: the film's cached one when it is still one of the film's candidates, else
 * fetched, shrunk to the slot and cached — ONE poster file per film, overwritten when the chosen
 * poster changes. The file is stamped with the key of the URL it came from (the poster as the film
 * lists it, not the smaller rendition fetched in its place), which is how a changed poster is told.
 */
class ShareCardPosters(store: ShareCardStore, download: PosterDownload, shrinker: PosterShrinker,
                       metrics: ShareCardMetrics, stopwatch: tools.Stopwatch) extends Logging {

  // One INFO line per failed poster, at most one a second (the rest at DEBUG).
  private val failureLog = new tools.LogThrottle(1000000000L, stopwatch)

  /** The first usable candidate — its URL, which the card's version hashes, and its slot image — or
   *  None when none can be had. `attempt` marks the [[PosterAttempt.Retry]] of a card drawn without its poster. */
  def load(filmId: CardId, candidates: Seq[String], attempt: PosterAttempt = PosterAttempt.First): Option[(String, BufferedImage)] = {
    val hit    = cached(filmId, candidates)
    val loaded = hit.orElse(candidates.iterator.flatMap(url => fetchAndCache(filmId, url).map(url -> _)).nextOption())
    metrics.posterCache(hit)
    metrics.posterLoad(ShareCardPosters.loadResult(hit.isDefined, candidates.nonEmpty, loaded.isDefined), attempt)
    loaded
  }

  private def cached(filmId: CardId, candidates: Seq[String]): Option[(String, BufferedImage)] = {
    val path = store.posterPath(filmId)
    ShareCardPosters.cachedUrl(store.version(path), candidates)
      .flatMap(url => tools.FileRead.of(ImageIO.read(path.toFile)).map(url -> _))
  }

  /** `url`'s poster — the first of its renditions that downloads, shrinks AND encodes — cached, or
   *  None. Any failure on the way, a thrown one included, only moves on to the next rendition (and
   *  the caller to the next candidate): one bad poster must never fail the render. */
  private def fetchAndCache(filmId: CardId, url: String): Option[BufferedImage] = {
    val attempts = PosterRendition.candidates(url).iterator.map { rendition =>
      download.fetch(rendition).flatMap { file =>
        try shrinker.coverSlot(file).map(image => image -> PosterPipeline.encodePoster(image))
        catch { case _: Exception => Left(PosterFailure.EncodeError) }
        finally { val _ = Files.deleteIfExists(file) }
      }
    }
    ShareCardPosters.firstWorking(attempts) match {
      case Right((image, bytes)) =>
        metrics.posterFetch(PosterFailure.None)
        cache(filmId, url, bytes)
        Some(image)
      case Left(reason) =>
        metrics.posterFetch(reason)
        logFailure(filmId, url, reason)
        None
    }
  }

  /** Keep the poster for the next render. Only a cache: a write it cannot make (the directory refusing
   *  a new file, which a card already on disk is still overwritten past, or an IO failure) leaves this
   *  render its poster and the next one a fetch. */
  private def cache(filmId: CardId, url: String, bytes: Array[Byte]): Unit =
    try store.writeAtomically(store.posterPath(filmId), bytes, ShareCardPosters.key(url))
    catch {
      case refused: NoRoomForShareCard => logger.debug(s"share card: poster for $filmId not cached: ${refused.getMessage}")
      case exception: java.io.IOException => logger.warn(s"share card: poster for $filmId not cached: ${exception.getMessage}")
    }

  /** The film, the host and why — what `poster_fetch_total{reason}` counts but cannot name. */
  private def logFailure(filmId: CardId, url: String, reason: String): Unit = {
    val host = tools.UrlHost.of(url).getOrElse("?")
    val line = s"share card: poster for $filmId from $host failed: $reason"
    if failureLog.admit().isDefined then logger.info(line) else logger.debug(line)
  }
}

/** Whether a poster load is a film's first, or the retry of a card drawn without its poster. */
enum PosterAttempt derives CanEqual {
  case First, Retry
}

/** What one poster load came to: only a load that went to the origin counts as `Succeeded` or `Failed`. */
enum PosterLoadResult {
  case Succeeded, Failed, NotAttempted
}

object ShareCardPosters {
  /** The cached poster's URL: the first of `candidates` whose key is the `version` the poster file carries. */
  private[sharecards] def cachedUrl(version: Option[String], candidates: Seq[String]): Option[String] =
    version.flatMap(key => candidates.find(ShareCardPosters.key(_) == key))

  /** Whether a load counts as a success, a failure or nothing at all (a cache hit, or a film with no candidate to try). */
  private[sharecards] def loadResult(hit: Boolean, anyCandidate: Boolean, loaded: Boolean): PosterLoadResult =
    if hit || !anyCandidate then PosterLoadResult.NotAttempted
    else if loaded then PosterLoadResult.Succeeded
    else PosterLoadResult.Failed

  /** The first of the lazily made `attempts` that worked, else the last one's reason (a decode error when there is none).
   *  Stops pulling at the first success. */
  @scala.annotation.tailrec
  private[sharecards] def firstWorking[A](attempts: Iterator[Either[String, A]],
                                          last: Either[String, A] = Left(PosterFailure.DecodeError)): Either[String, A] =
    if !attempts.hasNext then last
    else attempts.next() match {
      case worked @ Right(_) => worked
      case failed            => firstWorking(attempts, failed)
    }

  /** A poster's key: 16 hex characters of the SHA-256 of its URL. */
  def key(url: String): String = tools.Digest.sha256Hex(url).take(16)
}

object HttpPosterDownload {
  private val DefaultDownloadTimeout = Duration.ofSeconds(20)
}
