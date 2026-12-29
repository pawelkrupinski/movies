package tools

import services.freshness.Freshness
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*
import models.FreshnessKind
import ratchets.testsupport.ThePoint.thePoint
import java.util.concurrent.ForkJoinPool

class CachingDetailFetchSpec extends AnyFlatSpec with Matchers {

  /** Each URL maps to a thunk so a response can flip. */
  private def countingFetch(responses: Map[String, () => String]) = new RequestLoggingHttpFetch(url => responses(url)())

  /** A fetch that fails the way a page the site answers `status` does. */
  private def statusFailure(status: Int): () => Nothing = () => throw new HttpStatusException(status, "GET", "gone", None)

  "CachingDetailFetch" should "fetch once and serve the cached body on repeat within the TTL" in {
    val under = countingFetch(Map("u" -> (() => "BODY")))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    c.get("u") shouldBe "BODY"
    c.get("u") shouldBe "BODY"
    under.calls shouldBe 1
  }

  it should "answer a reply (what HttpRead asks for) from the same memory as a get" in {
    val under = countingFetch(Map("u" -> (() => "BODY")))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    c.getReply("u", Map.empty).body shouldBe "BODY"
    c.get("u") shouldBe "BODY"
    c.getReply("u", Map("X" -> "1")).body shouldBe "BODY"
    under.calls shouldBe 1
  }

  it should "re-fetch once the TTL has elapsed" in {
    val tick = new MutableClock(java.time.Instant.EPOCH)
    val under = countingFetch(Map("u" -> (() => "BODY")))
    val c = new CachingDetailFetch(under, ttl = 1.hour, ticker = tick.ticker, maintenance = ForkJoinPool.commonPool())
    c.get("u")
    tick.advanceSeconds(2.hours.toSeconds)
    c.get("u")
    under.calls shouldBe 2
  }

  it should "NOT cache a failed fetch, so a transient blip isn't pinned for the TTL" in {
    var fail = true
    val under = countingFetch(Map("u" -> (() => if fail then throw new RuntimeException("boom") else "OK")))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    a[RuntimeException] should be thrownBy c.get("u")
    fail = false
    thePoint {
      c.get("u") shouldBe "OK" // retried — not serving a cached failure
      under.calls shouldBe 2
    }
  }

  it should "cache each URL independently" in {
    val under = countingFetch(Map("a" -> (() => "A"), "b" -> (() => "B")))
    val c = new CachingDetailFetch(under, maintenance = ForkJoinPool.commonPool())
    c.get("a"); c.get("b"); c.get("a"); c.get("b")
    under.calls shouldBe 2
  }

  /** A 404/410 says something permanent about the URL, unlike a blip. Kinoteka and
   *  Cinema City between them serve 98 permanently-missing detail pages in the Polish
   *  corpus; with every failure re-tried, each one is re-fetched on EVERY scrape pass,
   *  forever, and the film it belongs to never gets the year/director its TMDB
   *  resolution is gated on. Same {404, 410} rule `HttpStatusException.isDurable` draws. */
  it should "remember a 404, so a permanently-missing detail page is fetched once" in {
    val under = countingFetch(Map("gone" -> statusFailure(404)))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    a [HttpStatusException] should be thrownBy c.get("gone")
    a [HttpStatusException] should be thrownBy c.get("gone")
    a [HttpStatusException] should be thrownBy c.get("gone")
    under.calls shouldBe 1
  }

  it should "remember a 410 the same way" in {
    val under = countingFetch(Map("gone" -> statusFailure(410)))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    a [HttpStatusException] should be thrownBy c.get("gone")
    a [HttpStatusException] should be thrownBy c.get("gone")
    under.calls shouldBe 1
  }

  it should "re-raise a remembered 404 with its status intact, not a bare failure" in {
    val under = countingFetch(Map("gone" -> statusFailure(404)))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    a [HttpStatusException] should be thrownBy c.get("gone")
    the [HttpStatusException] thrownBy c.get("gone") should have (Symbol("code") (404))
  }

  it should "still retry a 500, which says nothing permanent about the URL" in {
    val under = countingFetch(Map("flaky" -> (() => throw new HttpStatusException(500, "GET", "flaky", None))))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maintenance = ForkJoinPool.commonPool())
    a [HttpStatusException] should be thrownBy c.get("flaky")
    a [HttpStatusException] should be thrownBy c.get("flaky")
    under.calls shouldBe 2
  }

  /** THE CACHE MUST EXPIRE BEFORE THE REFRESH COMES ROUND, and for three months it
   *  did not. This cache was added 2026-06-06 to stop the slow scrapers re-fetching
   *  every detail page on every minutes-apart pass, when `fetch()` itself pulled
   *  detail inline. Within 48 hours every one of those clients was converted to
   *  deferred queue detail (7443df050, 620ea5c2b, a6c076699), and detail became a
   *  reaper-driven task refreshed once per `FreshnessKind.DetailEnrich` window. The
   *  TTL was never revisited.
   *
   *  With a 12h TTL over a 6h refresh window, every SECOND scheduled refresh was
   *  answered from cache: identical bytes, re-parsed to an identical detail, then
   *  stamped `lastFetchedAt = now`. It could not observe a change, so the corpus
   *  carried 12h-old detail while the freshness stamp claimed 6h. The cache has to
   *  expire first, or the refresh it sits in front of is not a refresh. */
  it should "expire before the detail refresh window, so a scheduled refresh is a real fetch" in {
    val refreshWindow = Freshness.ttlFor(FreshnessKind.DetailEnrich)
      .getOrElse(fail("DetailEnrich lost its TTL; this cache's TTL is defined against it"))
    thePoint {
      withClue(s"cache TTL ${CachingDetailFetch.DefaultTtl} vs detail refresh window $refreshWindow — ") {
        CachingDetailFetch.DefaultTtl should be < refreshWindow
      }
    }
  }

  /** THE BOUND IS BYTES, NOT ENTRIES. `maximumSize(10000)` counted entries whose
   *  size spans four orders of magnitude, so it never engaged: worker-pl was found
   *  holding 1,015 cached bodies worth 228 MiB — 73% of its 313 MiB old gen — while
   *  9,000 entries below the count bound. Each body here is 400 KiB, so a 1 MiB
   *  budget holds two; asking for a third must evict the least-recently-used one
   *  rather than grow. */
  it should "evict by total body size, so a few large pages cannot fill the heap" in {
    val big   = "x" * (400 * 1024)
    val under = countingFetch(Map("a" -> (() => big), "b" -> (() => big), "c" -> (() => big)))
    val c = new CachingDetailFetch(under, ttl = 1.hour, maxBytes = 1024 * 1024,
                                   maintenance = (r: Runnable) => r.run())
    c.get("a"); c.get("b"); c.get("c")
    under.calls shouldBe 3
    c.get("c"); c.get("b")
    under.calls shouldBe 3   // the two most recent still cached
    c.get("a")
    thePoint {
      under.calls shouldBe 4   // the oldest was evicted to stay inside the budget
    }
  }

  /** A Polish detail page is stored UTF-16 — `ł`/`ż` are outside Latin-1, so the
   *  compact-String optimisation is off and every char costs two bytes. That is
   *  half of why worker-pl blew its heap where the bigger UK corpus did not, so
   *  the weigher has to charge the bytes actually retained, not the char count. */
  it should "charge a non-Latin-1 body the two bytes per char it actually retains" in {
    val weigh = (s: String) => CachingDetailFetch.RetainedBytes.weigh("url", CachingDetailFetch.Body(s))
    weigh("abc")           shouldBe 3   // Latin-1: compact, one byte per char
    weigh("Kino Miejskie") shouldBe 13
    weigh("łłł")           shouldBe 6   // outside Latin-1: UTF-16, two bytes per char
    weigh("Kino Wisła")    shouldBe 20  // ONE such char makes the WHOLE string UTF-16
  }

  /** Weight 0 reads to Caffeine as "never evict", which would pin remembered
   *  failures for the whole TTL no matter how many a broken host produced. */
  it should "give a remembered failure a non-zero weight" in {
    CachingDetailFetch.RetainedBytes.weigh("url", CachingDetailFetch.Gone(404)) should be > 0
  }

  it should "let a remembered 404 expire with the TTL, so a restored page comes back" in {
    val tick  = new MutableClock(java.time.Instant.EPOCH)
    var fail  = true
    val under = countingFetch(Map("u" -> (() => if fail then throw new HttpStatusException(404, "GET", "u", None) else "BACK")))
    val c = new CachingDetailFetch(under, ttl = 1.hour, ticker = tick.ticker, maintenance = ForkJoinPool.commonPool())
    a [HttpStatusException] should be thrownBy c.get("u")
    fail = false
    tick.advanceSeconds(2.hours.toSeconds)
    thePoint {
      c.get("u") shouldBe "BACK"
    }
  }
}
