package services.enrichment

import models.CacheKey

import models.MovieRecord
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters._
import scala.util.{Failure, Success, Try}

/**
 * The shared rating-site flow's URL-then-score corpus walk on its own. A site whose port records when it is asked
 * pins the walk's contract here — find, then read off the URL the row NOW holds, then persist through the cache's
 * write path, then tell the cadence — instead of leaving it to be inferred from the MC / RT specs.
 */
class SiteRatingsSpec extends AnyFlatSpec with Matchers {

  private val urlA = "https://scores.example/a"
  private val urlB = "https://scores.example/b"
  private val urlC = "https://scores.example/c"
  private val urlD = "https://scores.example/d"

  /** Scores by URL; an unmapped URL throws on read. `discover` maps a row to what finding its page does: find a URL,
   *  or fail. The fake keeps its URL and score in the Metacritic fields — the flow itself is field-agnostic. */
  private class RecordingSite(scores: Map[String, Option[Int]], discover: Map[CacheKey, Try[String]]) extends SiteRatings.Site[Int] {
    val events = new ConcurrentLinkedQueue[String]
    val name      = "Fake"
    val walkLabel = "Fake refresh"
    val columns: SiteRatings.Columns[Int] = RatingColumns.Metacritic.copy(
      withScore = (row, score) => { events.add(s"persist ${row.metacriticUrl.get}"); row.copy(metascore = score) },
      badge     = score => s"$score!")

    def find(key: CacheKey, row: MovieRecord)(using services.evidence.LatestTitleYear): Option[SiteRatings.Found[Int]] = {
      events.add(s"resolve ${key.cleanTitle}")
      discover.get(key).map(found => SiteRatings.Found.Link(found.get))
    }

    def read(key: CacheKey, row: MovieRecord, url: String)(using services.evidence.LatestTitleYear): SiteRatings.PageRead[Int] = {
      events.add(s"fetch $url")
      SiteRatings.PageRead.Scored(scores.getOrElse(url, throw new RuntimeException(s"HTTP 503 $url")))
    }
  }

  "the walk" should "re-resolve, fetch off the URL the row now holds, persist, and tell the cadence — per row, in that order" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(tmdbId = Some(1), metacriticUrl = Some(urlA), metascore = Some(1))),  // score moves
      ("B", None, MovieRecord(tmdbId = None,    metacriticUrl = Some(urlB), metascore = Some(2))),  // no tmdbId: no re-resolve; unchanged
      ("C", None, MovieRecord(tmdbId = Some(3), metacriticUrl = None,       metascore = None)),     // URL discovered, then scored off it
      ("D", None, MovieRecord(tmdbId = None,    metacriticUrl = Some(urlD), metascore = Some(4)))   // fetch throws
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val keyOf = (title: String) => cache.keyOf(title, None)
    val cadence = new ConcurrentLinkedQueue[(CacheKey, Option[Int], Option[String])]
    val site = new RecordingSite(
      scores   = Map(urlA -> Some(9), urlB -> Some(2), urlC -> Some(7)),
      discover = Map(keyOf("C") -> Success(urlC)))
    val refresher = new SiteRatings(cache, site, site.columns, tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned, (key, tmdbId, value) => cadence.add((key, tmdbId, value)))

    val result = refresher.refreshAll()

    val events = site.events.asScala.toSeq
    def rowEvents(title: String, url: String) =
      events.filter(e => e.endsWith(s" ${keyOf(title).cleanTitle}") || e.endsWith(s" $url"))
    rowEvents("A", urlA) shouldBe Seq(s"resolve ${keyOf("A").cleanTitle}", s"fetch $urlA", s"persist $urlA")
    rowEvents("B", urlB) shouldBe Seq(s"fetch $urlB")
    rowEvents("C", urlC) shouldBe Seq(s"resolve ${keyOf("C").cleanTitle}", s"fetch $urlC", s"persist $urlC")
    rowEvents("D", urlD) shouldBe Seq(s"fetch $urlD")

    cache.get(keyOf("A")).flatMap(_.metascore) shouldBe Some(9)
    cache.get(keyOf("B")).flatMap(_.metascore) shouldBe Some(2)
    cache.get(keyOf("C")).map(r => (r.metacriticUrl, r.metascore)) shouldBe Some((Some(urlC), Some(7)))
    cache.get(keyOf("D")).flatMap(_.metascore) shouldBe Some(4)   // a failed fetch leaves the stored score alone

    // The cadence hears the badge of every moved score, keyed by the snapshot row's tmdbId.
    cadence.asScala.toSet shouldBe Set((keyOf("A"), Some(1), Some("9!")), (keyOf("C"), Some(3), Some("7!")))

    result.walked     shouldBe Some(4)
    result.changed    shouldBe Some(2)
    result.discovered shouldBe Some(1)
    result.failed     shouldBe Some(1)
    result.message should include ("2 score(s) changed, 1 URL(s) newly discovered, 1 failed")
  }

  it should "count a failed re-resolution and still refresh the score off the URL the row already had" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("E", None, MovieRecord(tmdbId = Some(5), metacriticUrl = Some(urlA), metascore = Some(5)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val key = cache.keyOf("E", None)
    val site = new RecordingSite(
      scores   = Map(urlA -> Some(6)),
      discover = Map(key -> Failure(new RuntimeException("soft-blocked"))))

    val result = new SiteRatings(cache, site, site.columns, tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned).refreshAll()

    site.events.asScala.toSeq shouldBe Seq(s"resolve ${key.cleanTitle}", s"fetch $urlA", s"persist $urlA")
    cache.get(key).flatMap(_.metascore) shouldBe Some(6)
    result.failed  shouldBe Some(1)
    result.changed shouldBe Some(1)
    result.message should include ("1 score(s) changed, 0 URL(s) newly discovered, 1 failed")
  }

  // A page read that carries no score (an RT scorecard that will not parse, a page without its score block)
  // keeps the row's, as the per-row refresh does: the walk once wrote it over the stored one as "changed".
  it should "keep the stored score when the page it re-reads carries none" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("G", None, MovieRecord(metacriticUrl = Some(urlA), metascore = Some(5)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val key = cache.keyOf("G", None)
    val site = new RecordingSite(scores = Map(urlA -> None), discover = Map.empty)

    val result = new SiteRatings(cache, site, site.columns, tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned).refreshAll()

    cache.get(key).flatMap(_.metascore) shouldBe Some(5)
    result.changed shouldBe Some(0)
  }

  "persistIfMoved" should "write only a score that differs from the stored one, and answer with the badge it became" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("F", None, MovieRecord(metacriticUrl = Some(urlA), metascore = Some(5)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val key = cache.keyOf("F", None)
    val site = new RecordingSite(scores = Map.empty, discover = Map.empty)
    val refresher = new SiteRatings(cache, site, site.columns, tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned)

    refresher.persistIfMoved(key, urlA, stored = Some(5), fresh = 5) shouldBe None
    site.events.asScala shouldBe empty
    cache.get(key).flatMap(_.metascore) shouldBe Some(5)

    refresher.persistIfMoved(key, urlA, stored = Some(5), fresh = 6) shouldBe Some("6!")
    site.events.asScala.toSeq shouldBe Seq(s"persist $urlA")
    cache.get(key).flatMap(_.metascore) shouldBe Some(6)
  }

  "A walk's re-read" should "leave the page's score, the score read off it, or the stored one when it read none" in {
    val page = SiteRatings.Page[Int](score = None, slot = None)
    SiteRatings.scoreAfter(SiteRatings.PageRead.Read(page), stored = Some(70)) shouldBe None
    SiteRatings.scoreAfter(SiteRatings.PageRead.Read(page.copy(score = Some(81))), stored = Some(70)) shouldBe Some(81)
    SiteRatings.scoreAfter(SiteRatings.PageRead.Scored(Some(64)), stored = Some(70)) shouldBe Some(64)
    SiteRatings.scoreAfter(SiteRatings.PageRead.Scored(None), stored = Some(70)) shouldBe Some(70)
  }

  "A read's verdict" should "drop the link of a denied page, note a shell, and clear a shell sighting only a row carrying one" in {
    val columns = RatingColumns.Metacritic
    val bare    = MovieRecord(metacriticUrl = Some(urlA))
    val seen    = bare.copy(metacriticShellSeenAt = Some(java.time.Instant.EPOCH))
    val denied  = SiteRatings.verdictOf(columns, bare, SiteRatings.PageRead.Denied("other film"), "mc F")
    denied.log shouldBe Some("mc F \u2192 other film, not this film \u2014 dropping the URL")
    denied.kept shouldBe None
    denied.write.map(_(bare).metacriticUrl) shouldBe Some(None)

    val shell = SiteRatings.verdictOf(columns, bare, SiteRatings.PageRead.Shell(java.time.Instant.EPOCH), "mc F")
    shell.kept shouldBe Some(SiteRatings.PageRead.Scored(None))
    shell.write.map(_(bare).metacriticShellSeenAt) shouldBe Some(Some(java.time.Instant.EPOCH))

    val good = SiteRatings.PageRead.Scored(Some(5))
    SiteRatings.verdictOf(columns, bare, good, "mc F") shouldBe SiteRatings.Verdict(None, None, Some(good))
    val cleared = SiteRatings.verdictOf(columns, seen, good, "mc F")
    cleared.kept shouldBe Some(good)
    cleared.write.map(_(seen).metacriticShellSeenAt) shouldBe Some(None)
  }
}
