package clients.biletyna

import _root_.tools.DedicatedThreads
import _root_.tools.ThePoint.thePoint
import clients.tools.{FakeHttpFetch, PatchedHttpFetch}
import com.github.benmanes.caffeine.cache.Ticker
import models._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.{BiletynaClient, BiletynaNationalFeed, BiletynaPlacePage}
import tools.{HttpFetch, RequestJournal}

import java.util.concurrent.{CountDownLatch, Executor, TimeUnit}
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration._

/** Replays biletyna's national event feed and three venues' place pages, all
 *  captured live 2026-09-27 within the same minute, so the two reads can be held
 *  to each other screening for screening. */
class BiletynaNationalFeedSpec extends AnyFlatSpec with Matchers {

  private val venues = Seq(
    KinoUciechaCzluchow -> BiletynaPlacePage("https://biletyna.pl/Czluchow/Kino-Uciecha"),
    KinoMuzaWloszczowa  -> BiletynaPlacePage("https://biletyna.pl/Wloszczowa/Dom-Kultury-we-Wloszczowie"),
    KinoMorskieOko      -> BiletynaPlacePage("https://biletyna.pl/Krasnystaw/Kino-Morskie-Oko"),
  )

  private def slots(movies: Seq[CinemaMovie]) =
    movies.flatMap(m => m.showtimes.map(s => (m.movie.title, s.dateTime, s.bookingUrl))).toSet

  // Loads on the asking thread, so a read is complete when `eventsAt` returns.
  private val onTheCaller: Executor = (load: Runnable) => load.run()

  private def feedOver(http: HttpFetch, ticker: Ticker = Ticker.systemTicker()) =
    new BiletynaNationalFeed(http, venues.map(_._2).toSet, onTheCaller, ticker = ticker)

  "a venue read off the national feed" should "list exactly the screenings its own place page does" in {
    val http = new FakeHttpFetch("biletyna-national")
    val feed = feedOver(http)
    for ((cinema, page) <- venues) {
      val central = new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()
      val own     = new BiletynaClient(http, page, cinema).fetch()
      central should not be empty
      slots(central) shouldBe slots(own)
    }
  }

  // The route changes from one scrape to the next (the venue that asks as the TTL runs out is read off its place page), so
  // a film fact only one of them states comes and goes: the place page's `duration` moved 70 venues' running times about
  // hourly, and took "André Rieu. Pada śnieg!" from 22 listings each time (Alert backtest #105).
  it should "state the same film facts as its own place page does, whichever of the two answered" in {
    val http = new FakeHttpFetch("biletyna-national")
    val feed = feedOver(http)
    def facts(movies: Seq[CinemaMovie]) = movies.map(m => (m.movie, m.director)).toSet
    thePoint {
      for ((cinema, page) <- venues)
        facts(new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()) shouldBe
          facts(new BiletynaClient(http, page, cinema).fetch())
    }
  }

  it should "read the feed once for every venue scraped inside its TTL, and never a place page" in {
    val http = new RequestJournal(new FakeHttpFetch("biletyna-national"))
    val feed = feedOver(http)
    for ((cinema, page) <- venues) new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()
    http.gets.toSeq shouldBe (1 to 7).map(BiletynaNationalFeed.pageUrl)
  }

  it should "read the feed again once its TTL has passed" in {
    val http  = new RequestJournal(new FakeHttpFetch("biletyna-national"))
    val now   = new AtomicLong(0L)
    val feed  = feedOver(http, () => now.get)
    val (cinema, page) = venues.head
    new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()
    now.addAndGet((BiletynaNationalFeed.DefaultTtl + 1.second).toNanos)
    new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()
    http.gets.count(_ == BiletynaNationalFeed.pageUrl(1)) shouldBe 2
  }

  "a venue whose feed read fails" should "fall back to its own place page, not read empty" in {
    // The place pages are recorded; the feed pages are not, so every feed read throws.
    val http = new FakeHttpFetch("filmweb-only-switch")
    val (cinema, page) = venues.head
    val movies = new BiletynaClient(http, page, cinema, nationalFeed = Some(feedOver(http))).fetch()
    slots(movies) shouldBe slots(new BiletynaClient(http, page, cinema).fetch())
    movies should not be empty
  }

  it should "not cost every other venue in the window the same failed feed read" in {
    val http = new RequestJournal(new FakeHttpFetch("filmweb-only-switch"))
    val now  = new AtomicLong(0L)
    val feed = feedOver(http, () => now.get)
    for ((cinema, page) <- venues) new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch()
    http.gets.count(_ == BiletynaNationalFeed.pageUrl(1)) shouldBe 1
    now.addAndGet((BiletynaNationalFeed.FailureHold + 1.second).toNanos)
    new BiletynaClient(http, venues.head._2, venues.head._1, nationalFeed = Some(feed)).fetch()
    http.gets.count(_ == BiletynaNationalFeed.pageUrl(1)) shouldBe 2
  }

  // Were the server to serve fewer records a page than `ipp` asks, page 1 would already be short,
  // and a walk that stops on a short page would keep a slice of the country as all of it.
  it should "read past a short first page when the server clamps its page size" in {
    val replay  = new FakeHttpFetch("biletyna-national")
    val page    = venues.head._2
    val path    = page.url.stripPrefix("https://biletyna.pl")
    import play.api.libs.json.{JsArray, JsValue, Json}
    val records: Seq[JsValue] = (1 to 7).flatMap(n => (Json.parse(replay.get(BiletynaNationalFeed.pageUrl(n))) \ "events").get match {
      case o: play.api.libs.json.JsObject => o.values.toSeq
      case a: JsArray                     => a.value.toSeq
      case _                              => Nil
    }).filter(r => (r \ "v2_hall_seo_url").asOpt[String].contains(path))
    records.size should be > 4
    val clamp   = records.size / 3   // three short pages and a remainder
    val clamped = new PatchedHttpFetch(replay)({ case url =>
      val n = url.split("page=").last.toInt
      Json.obj("status" -> true, "events" -> JsArray(records.slice((n - 1) * clamp, n * clamp))).toString
    })
    feedOver(clamped).eventsAt(page).map(_.size) shouldBe Some(records.size)
  }

  "a venue the feed files nothing under" should "be read off its own place page" in {
    val http = new RequestJournal(new FakeHttpFetch("biletyna-national"))
    val feed = new BiletynaNationalFeed(http, Set.empty, onTheCaller)   // knows none of our halls
    val (cinema, page) = venues.head
    new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch() should not be empty
    http.gets should contain (page.url)
  }

  // The whole country is ~28 s and ~14 MB of feed (2026-11-18), the place page about one second. Read
  // inside the scrape that first asked, it ran that venue past biletyna's 8 s adaptive budget: the
  // scrape timed out, and with the feed failing every time the TTL ran out, so did that venue's every
  // scrape -- MDK Opoczno and Wawerska Strefa Kultury paged "nothing is covering it" (2026-11-12, -14).
  "a venue scraped while the feed is being read" should "be read off its own place page, not wait for the feed" in {
    val replay  = new FakeHttpFetch("biletyna-national")
    val release = new CountDownLatch(1)
    val http    = new RequestJournal(new PatchedHttpFetch(replay)({
      case url if url.startsWith("https://biletyna.pl/ajax/events?ipp=") => release.await(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); replay.get(url)
    }))
    val now   = new AtomicLong(0L)
    val loads = new java.util.concurrent.ConcurrentLinkedQueue[Thread]()
    val feed  = new BiletynaNationalFeed(http, venues.map(_._2).toSet, (load: Runnable) => { loads.add(DedicatedThreads.started(load)); () },
      ticker = () => now.get)
    val (cinema, page) = venues.head
    // read off the place page while the feed is held: a scrape waiting for the feed would have read it instead
    new BiletynaClient(http, page, cinema, nationalFeed = Some(feed)).fetch() should not be empty
    http.gets should contain (page.url)
    release.countDown()
    def awaitRead() = tools.Eventually.eventually(feed.eventsAt(page).map(_.size).getOrElse(0) should be > 0)
    // once read, the feed serves the venue, and was read only once
    awaitRead()
    http.gets.count(_ == BiletynaNationalFeed.pageUrl(1)) shouldBe 1
    // and its TTL runs from when the read finished, so it is read again once that has passed. The cache sets that
    // expiry in a callback that runs on the read's thread just AFTER the read reports done: advanced before it ran,
    // the clock made the expiry TTL from the advanced time, no second read came, and the count stayed 1 (Main #2605).
    // Every load thread has finished, callbacks included, before the clock moves.
    loads.forEach(thread => thread.join(tools.SpecTimeouts.Io.toMillis))
    now.addAndGet((BiletynaNationalFeed.DefaultTtl + 1.second).toNanos)
    awaitRead()
    http.gets.count(_ == BiletynaNationalFeed.pageUrl(1)) shouldBe 2
  }

  "BiletynaNationalFeed.morePages" should "go on past a full page, check a short first page against the second, and stop on a short one" in {
    def page(size: Int) = Seq.fill(size)(services.cinemas.pl.BiletynaWire.FeedRecord.Empty)
    val full = BiletynaNationalFeed.PageSize
    BiletynaNationalFeed.morePages(Seq(page(full))) shouldBe true
    BiletynaNationalFeed.morePages(Seq(page(0))) shouldBe false
    BiletynaNationalFeed.morePages(Seq(page(3))) shouldBe true                     // a clamp? ask the second
    BiletynaNationalFeed.morePages(Seq(page(3), page(3))) shouldBe true            // the server's page size is 3
    BiletynaNationalFeed.morePages(Seq(page(3), page(2))) shouldBe false
    BiletynaNationalFeed.morePages(Seq(page(3), page(0))) shouldBe false           // no clamp: the country is that short
    BiletynaNationalFeed.morePages(Seq(page(full), page(full - 1))) shouldBe false
  }
}
