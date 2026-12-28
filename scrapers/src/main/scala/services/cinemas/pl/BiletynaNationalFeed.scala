package services.cinemas.pl

import java.net.URI
import java.util.concurrent.{CompletableFuture, Executor}

import scala.concurrent.duration.*
import scala.util.Try

import com.github.benmanes.caffeine.cache.{AsyncCache, Expiry, Ticker}
import services.cinemas.common.ListingPages
import tools.{HttpFetch, HttpRead}

/**
 * Every biletyna.pl event in the country, read off the site's own `/ajax/events`
 * feed a few pages at a time, and handed to each venue's [[BiletynaClient]] as the
 * slice filed under its place page.
 *
 * Why: biletyna 403s our datacenter IP, so every request it gets goes through the
 * paid residential proxy. One place page per venue — plus the feed pages a busy
 * venue needs past the page's 50-event cap — came to ~110 proxied requests a pass
 * for 82 venues; the national feed is ~7 (16,254 events, 14.6 MB, measured
 * 2026-09-27). Each record names its hall by the same path as our place page
 * (`v2_hall_seo_url` = `/Czluchow/Kino-Uciecha`), so the attribution is exact:
 * three venues compared screening for screening that day matched 20/20, 49/49 and
 * 33/33 by booking id.
 *
 * All categories are read, not only films: biletyna files some screened broadcasts
 * (André Rieu) as concerts, which the client keeps and the live stage programme
 * it drops — the same records either way, so the same decision.
 *
 * The whole programme is fetched at most once per [[ttl]], however many venue
 * scrapes ask in that window, and only the records of `halls` (our venues) are
 * kept. A failed read throws, so the caller falls back to the venue's own place
 * page rather than reading empty — and is held for [[FailureHold]], so the other
 * venues scraped meanwhile go straight to their place pages instead of each
 * re-reading a feed that just failed through the paid proxy.
 *
 * The read runs on `loadOn`, never inside the scrape that asked: the whole country is ~28 s
 * (2026-11-18) against the ~1 s place page biletyna's adaptive budget is sized by, so the venue
 * that asked as the TTL ran out timed out instead -- every time, for a venue scraped first
 * (MDK Opoczno, Wawerska Strefa Kultury). A venue scraped while it is being read is read off
 * its own place page, as one the feed doesn't know is.
 */
class BiletynaNationalFeed(http: HttpFetch, halls: Set[BiletynaPlacePage], loadOn: Executor,
                           ttl: FiniteDuration = BiletynaNationalFeed.DefaultTtl,
                           ticker: Ticker = Ticker.systemTicker()) {
  import BiletynaNationalFeed.*

  private val wanted: Set[HallPath] = halls.map(pathOf)

  // A read in flight does not expire; a finished one from when it finished.
  private val programme: AsyncCache[Unit, Try[Map[HallPath, Vector[BiletynaWire.FeedRecord]]]] =
    // One key (the feed is one document), so a bound of one says what it holds.
    tools.BoundedCache.ofSize(1)
      .expireAfter(Expiry.creating[Unit, Try[Map[HallPath, Vector[BiletynaWire.FeedRecord]]]]((_, read) =>
        java.time.Duration.ofNanos((if read.isSuccess then ttl else FailureHold.min(ttl)).toNanos)))
      .executor(loadOn)
      .ticker(ticker)
      .buildAsync[Unit, Try[Map[HallPath, Vector[BiletynaWire.FeedRecord]]]]()

  /** The feed's records for `page`'s hall, or `None` when the feed files nothing
   *  under it or is still being read — such a venue is read off its own page instead.
   *  Throws the read's failure while that is held. */
  def eventsAt(page: BiletynaPlacePage): Option[Seq[BiletynaWire.FeedRecord]] = {
    val read = programme.get((), (_: Unit, executor: Executor) => CompletableFuture.supplyAsync(() => Try(load()), executor))
    Option.when(read.isDone)(read.join()).flatMap(_.fold(throw _, _.get(pathOf(page))))
  }

  private def records(feedPage: Int): Seq[BiletynaWire.FeedRecord] =
    BiletynaClient.feedRecords(s"national feed page $feedPage", HttpRead.page(http, pageUrl(feedPage)))

  private def ours(page: Seq[BiletynaWire.FeedRecord]): Seq[(HallPath, BiletynaWire.FeedRecord)] =
    page.flatMap(r => r.hallPath.map(HallPath(_)).filter(wanted).map(_ -> r))

  private def load(): Map[HallPath, Vector[BiletynaWire.FeedRecord]] =
    ListingPages.walkWhole(MaxPages, s"biletyna's national event feed did not end after $MaxPages pages")(records)(morePages)
      .flatMap(ours).toVector.groupMap(_._1)(_._2)
}

object BiletynaNationalFeed {
  /** Short against the venue scrape cadence, so a new screening shows within a
   *  pass or two; long enough that one fetch serves every venue scraped in it. */
  val DefaultTtl: FiniteDuration = 20.minutes

  /** How long a failed read is answered from memory: long enough to spare the venues
   *  scraped right after it, short enough that a blip costs a pass, not the TTL. */
  val FailureHold: FiniteDuration = 5.minutes

  // 16,254 events in 7 pages; the ceiling is headroom, not a guess at growth.
  val PageSize = 2500
  private val MaxPages     = 20

  /** Does another feed page follow `pages`: the last one is full. The walk ends on a page shorter than the page size;
   *  if the server served fewer per page than `ipp` asked -- a clamp -- the FIRST page is already short, and stopping
   *  there kept a slice of the country as the whole of it. So a short first page is checked against the second:
   *  anything there means the server's own page size is the first page's. */
  def morePages(pages: Seq[Seq[BiletynaWire.FeedRecord]]): Boolean = pages match {
    case Seq(first) => first.nonEmpty
    case Seq(first, second, rest*) =>
      val pageSize = if first.size < PageSize && first.nonEmpty && second.nonEmpty then first.size else PageSize
      rest.lastOption.getOrElse(second).size >= pageSize
    case _ => false
  }

  def pageUrl(feedPage: Int): String = s"https://biletyna.pl/ajax/events?ipp=$PageSize&page=$feedPage"

  /** A hall's path, as the feed's `v2_hall_seo_url` spells it. */
  opaque type HallPath = String
  object HallPath { def apply(value: String): HallPath = value; extension (x: HallPath) def value: String = x; given CanEqual[HallPath, HallPath] = CanEqual.derived }

  private[pl] def pathOf(page: BiletynaPlacePage): HallPath =
    HallPath(URI.create(page.url).getPath.stripSuffix("/"))
}
