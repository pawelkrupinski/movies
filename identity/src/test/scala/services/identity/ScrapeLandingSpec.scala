package services.identity

import java.time.Instant

import scala.util.{Failure, Success}

import models.{Cinema, Multikino, SuccessfulScrape}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.identity.vocabulary.{ListingIntake, ListingLanding}
import services.movies.ListingIntakeMetrics
import services.scrapes.{InMemoryScrapeArchiveRepository, InMemoryScrapeGuardLedger}
import tools.{GuardedWrite, VersionedWrite}

/** How a landing ends: [[ScrapeLanding.Landed.of]] from the retried write's end, and the listing write's own failure. */
class ScrapeLandingSpec extends AnyFlatSpec with Matchers with ListingIntakeFixture {

  private val landing = ListingLanding.Landing(Nil, ListingIntake.Verdict(Nil, models.ScrapeGuardState.Fresh, ListingIntake.Outcome.Kept), None, None)

  "a landing's result" should "be Filed when its writes stand" in {
    ScrapeLanding.Landed.of(Success(GuardedWrite.Landed(landing))) shouldBe ScrapeLanding.Landed.Filed(landing)
  }

  it should "be Contended with the attempts made when a document kept moving" in {
    ScrapeLanding.Landed.of(Success(GuardedWrite.ChangedUnderYou(5))) shouldBe ScrapeLanding.Landed.Contended(5)
  }

  it should "be Unread with the failure when its documents could not be read" in {
    val cause = new RuntimeException("mongo down")
    ScrapeLanding.Landed.of(Failure(cause)) shouldBe ScrapeLanding.Landed.Unread(cause)
  }

  it should "be Unread, naming that a landing always decides, when no write was needed" in {
    val landed = ScrapeLanding.Landed.of(Success(GuardedWrite.Unneeded))
    landed match {
      case ScrapeLanding.Landed.Unread(cause: IllegalStateException) if cause.getMessage == "a landing always decides" => succeed
      case other                                                                                                      => fail(s"expected Unread, got $other")
    }
    landed.decided shouldBe false
  }

  "a landed scrape" should "be decided unless its documents could not be read" in {
    ScrapeLanding.Landed.Filed(landing).decided shouldBe true
    ScrapeLanding.Landed.Contended(5).decided shouldBe true
    ScrapeLanding.Landed.Filed(landing).filed shouldBe Some(landing)
    ScrapeLanding.Landed.Contended(5).filed shouldBe None
  }

  // ScrapeLanding.report: each guard verdict a filed landing reached is counted -- the reject rate the guard alerts read
  // (kinowo_worker_scrape_guard_verdicts_total); the first, healthy landing counts none.
  "a filed landing" should "count the guard verdicts its judgement reached" in {
    val verdicts = new java.util.concurrent.ConcurrentLinkedQueue[(String, String)]
    val metrics  = new ListingIntakeMetrics {
      def recordGuardVerdict(guard: String, verdict: String): Unit = { verdicts.add(guard -> verdict); () }
      def recordWriteSkipped(reason: String): Unit                  = ()
    }
    val accepted = new InMemoryScrapeArchiveRepository
    val lands    = new ScrapeLanding(accepted, new InMemoryScrapeArchiveRepository, new InMemoryScrapeGuardLedger, normalizer, 3, metrics)
    def offer(titles: String*) = ListingIntake.Offer(titles.map(film(Multikino, _, 0)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    lands.land(Multikino, offer((1 to 30).map(n => s"Film $n")*), Instant.parse("2026-09-26T10:00:00Z"), start) shouldBe a[ScrapeLanding.Landed.Filed]
    verdicts.isEmpty shouldBe true
    lands.land(Multikino, offer("Film 1"), Instant.parse("2026-09-26T10:05:00Z"), start) shouldBe a[ScrapeLanding.Landed.Filed]
    thePoint {
      verdicts.toArray.toSeq shouldBe Seq(ListingIntakeMetrics.Guard.Breadth -> ListingIntakeMetrics.Verdict.Reject)
    }
  }

  "a landing whose listing write failed" should "be filed all the same: the next scrape decides again" in {
    val accepted = new InMemoryScrapeArchiveRepository {
      override def replaceListingIf(expected: Long, cinema: Cinema, city: Option[String], scrape: SuccessfulScrape): VersionedWrite =
        VersionedWrite.Failed
    }
    val lands = new ScrapeLanding(accepted, new InMemoryScrapeArchiveRepository, new InMemoryScrapeGuardLedger, normalizer, 3, ListingIntakeMetrics.noop)

    val landed = lands.land(Multikino, ListingIntake.Offer(Seq(film(Multikino, "Lalka", 0)), listingIsComplete = true, sourceKey = None, viaFallback = false),
      Instant.parse("2026-09-26T10:00:00Z"), start)

    landed shouldBe a[ScrapeLanding.Landed.Filed]
  }
}
