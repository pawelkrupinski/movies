package services.sharecards

import models.{CardId, CitySlug, ScreeningId}

import services.tasks.WorkerId

import tools.TempDirectories
import models.{CityScreening, Country, ResolvedMovie, ResolvedRatings, Showtime}
import services.readmodel.InMemoryReadModelRepository
import services.tasks.InMemoryTaskQueue

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}
import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}
import java.util.concurrent.atomic.AtomicInteger
import javax.imageio.ImageIO

/** What the share-card specs share: a temp directory store, a counting poster download that
 *  serves real JPEG bytes, a film, and a service wired over in-memory fakes. */
object ShareCardTestKit {
  val T0: Instant = Instant.parse("2026-06-01T10:00:00Z")
  def clockAt(at: Instant): Clock = Clock.fixed(at, ZoneOffset.UTC)

  /** A writer that runs each event on the caller's thread, done before the call returns: what a spec looking at the
   *  backfill's state right after an event drives it with. */
  val OnCaller: java.util.concurrent.Executor = _.run()

  /** A store over a fresh directory `temp` makes: a suite passes its `ScratchDirectories.tempDirectory`; a [[Rig]]'s
   *  default store goes when the test JVM exits ([[TempDirectories]]). */
  def tempStore(temp: String => Path = TempDirectories.create): ShareCardStore = {
    val store = new ShareCardStore(temp("share-cards-"))
    assert(store.usable)
    store
  }

  /** A real, decodable poster: a 600×900 JPEG. */
  lazy val posterJpeg: Array[Byte] = {
    val image = new BufferedImage(600, 900, BufferedImage.TYPE_INT_RGB)
    val g = image.createGraphics()
    g.setColor(new Color(0x33, 0x66, 0x99)); g.fillRect(0, 0, 600, 900)
    g.setColor(Color.ORANGE); g.fillOval(100, 200, 400, 400); g.dispose()
    val out = new ByteArrayOutputStream()
    ImageIO.write(image, "jpg", out)
    out.toByteArray
  }

  /** Serves [[posterJpeg]] for every URL outside `failing`, counting each fetch per URL. */
  open class CountingDownload(failing: Set[String] = Set.empty) extends PosterDownload {
    val calls = new java.util.concurrent.ConcurrentHashMap[String, AtomicInteger]()
    def total: Int = { import scala.jdk.CollectionConverters.*; calls.values.asScala.map(_.get).sum }
    def fetch(url: String): Either[String, Path] = {
      calls.computeIfAbsent(url, _ => new AtomicInteger()).incrementAndGet()
      if failing(url) then Left(PosterFailure.Http4xx)
      else Right(Files.write(TempDirectories.createFile("poster-", ".img"), posterJpeg))
    }
  }

  /** The bounded JDK decode only — no vips, so a spec runs the same on every machine. A fresh
   *  one per caller: each owns its decode gate, the way each worker process does, so one spec's
   *  (or one simulated worker's) shrinks never queue behind another's. */
  def newJavaShrinker(): VipsPosterShrinker = new VipsPosterShrinker(binary = None)

  val ratings: ResolvedRatings = ResolvedRatings(Some(7.8), None, Some(81), "", Some(91), "", None, "")

  def film(id: String = "f0123456789abcd", poster: String = "https://cdn.example/poster-a.jpg",
           ratings: ResolvedRatings = ratings, title: String = "Diuna"): ResolvedMovie =
    ResolvedMovie(_id = CardId(id), title = title, originalTitle = None, posterUrl = Some(poster), fallbackPosterUrls = Nil,
      runtimeMinutes = Some(155), releaseYear = Some(2021), genres = Seq("Sci-Fi"), countries = Nil,
      directors = Seq("Denis Villeneuve"), cast = Nil, synopsis = Some("Paul Atryda."), trailerUrls = Nil,
      ratings = ratings, weightedRating = 8.0)

  def screening(filmId: CardId, city: String = "poznan"): CityScreening =
    CityScreening(_id = ScreeningId(s"$filmId|$city|Kino Muza"), filmId = filmId, city = CitySlug(city), cinema = "Kino Muza", filmUrl = None,
      showtimes = Seq(Showtime(LocalDateTime.of(2026, 6, 2, 18, 0), None)))

  /** Every waiting task, oldest `submittedAt` first — claimed (and completed) at a far-future
   *  instant so a `notBefore` never hides one. */
  def drain(queue: InMemoryTaskQueue): Seq[services.tasks.Task] = {
    import scala.concurrent.duration.*
    Iterator.continually(queue.claim(WorkerId("spec"), 1.minute, T0.plusSeconds(365L * 86400)))
      .takeWhile(_.isDefined).flatten.map { task => queue.complete(task.id, WorkerId("spec")); task }.toSeq
  }

  open class Rig(val store: ShareCardStore = tempStore(), val clock: Clock = clockAt(T0),
                  val download: CountingDownload = new CountingDownload(),
                  val readModel: InMemoryReadModelRepository = new InMemoryReadModelRepository) {
    val queue     = new InMemoryTaskQueue
    val metrics: ShareCardMetrics = ShareCardMetrics.noop
    val shrinker  = newJavaShrinker()
    lazy val posters = new ShareCardPosters(store, download, shrinker, metrics, _root_.tools.SpecStopwatch.Frozen)
    /** The fleet's re-scrape queue, as every simulated worker of a spec shares it. */
    val rescrapeStore = new InMemoryFacebookRescrapeStore
    lazy val service = new ShareCardService(Country.default, store, new ShareCardDrawing(store, posters, metrics, clock),
      ShareCardService.Outbox(queue, new FacebookRescrapeQueue(rescrapeStore, Country.default.code)), metrics, clock)
  }
}
