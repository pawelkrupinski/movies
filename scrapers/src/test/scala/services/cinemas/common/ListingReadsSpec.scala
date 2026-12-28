package services.cinemas.common

import tools.SpecPool
import models.{CinemaMovie, KinoMuza, Movie, Multikino, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.StubCinemaScraper
import services.cinemas.UnreadLedger.unreadLedger
import services.scrapes.InMemoryScrapeArchiveRepository

import java.io.IOException
import java.time.LocalDateTime
import java.util.concurrent.Executors
import tools.HostScrapeStats
import scala.util.{Failure, Success}

/**
 * A listing is complete only when every page its scrape read answered — decided from the read
 * outcomes in the shared walks, never declared by a client. It used to tolerate a failed page
 * and still hand the cache a COMPLETE listing, whose prune then deleted every film that lived
 * only on that page.
 */
class ListingReadsSpec extends AnyFlatSpec with Matchers {

  private val down = new IOException("day page 503")
  private def film(title: String) =
    CinemaMovie(Movie(title), Multikino, None, None, None, Nil, Nil, Seq(Showtime(LocalDateTime.of(2026, 8, 1, 18, 0), None)))

  "a walk's failed page" should "make the scope's listing incomplete, while a walk that read every page leaves it complete" in {
    val (_, failedOne) = ListingReads.during(ListingPages.requireAnyReached(Seq(Success(1), Failure(down))))
    failedOne.complete shouldBe false
    failedOne.failed shouldBe Seq(down)
    val (_, allRead) = ListingReads.during(ListingPages.requireAnyReached(Seq(Success(1), Success(2))))
    allRead.complete shouldBe true
  }

  it should "still fail the scrape when every page failed" in {
    an[IOException] should be thrownBy ListingReads.during(ListingPages.requireAnyReached(Seq(Failure(down))))
  }

  "ListingPages.readEach" should "report a page that failed" in {
    val (pages, reads) = ListingReads.during(
      ListingPages.readEach("spec", Seq("a", "b"), identity[String])(url => if url == "b" then throw down else url))
    pages shouldBe Seq("a" -> "a")
    reads.complete shouldBe false
  }

  "ScrapeHorizon's walk" should "report a day whose probe threw" in {
    val today = java.time.LocalDate.of(2026, 8, 1)
    val (_, reads) = ListingReads.during(
      ScrapeHorizon.liveDays(today, maxEmptyDays = 2)(day => if day == today.plusDays(1) then throw down else day == today))
    reads.complete shouldBe false
  }

  "attempt" should "keep a failed attempt's page failures out of the retry that succeeded" in {
    val (_, reads) = ListingReads.during {
      scala.util.Try(ListingReads.attempt { ListingReads.pageFailed(down); throw down })
      ListingReads.attempt(ListingReads.pageFailed(new IOException("this one counts")))
    }
    reads.failed.map(_.getMessage) shouldBe Seq("this one counts")
  }

  "a ledger" should "reach a page read on another thread as a value, no per-thread scope to carry over" in {
    SpecPool.using(1) { pool =>
      val (_, reads) = ListingReads.during {
        pool.submit(new Runnable { def run(): Unit = ListingReads.pageFailed(down) }).get()
      }
      reads.complete shouldBe false
    }
  }

  "a page the upstream says is gone (404)" should "leave the listing complete — it is an answer" in {
    val (_, reads) = ListingReads.during(ListingReads.pageFailed(new tools.HttpStatusException(404, "GET", "https://x/day-9", None)))
    reads.complete shouldBe true
  }

  "a record into the unread ledger (a spec that reads no page outcome)" should "be dropped" in {
    noException should be thrownBy ListingReads.pageFailed(down)(using summon[ListingLedger])
  }

  "a scraper fetched with a ledger passed" should "record its page failures into it" in {
    val stub = new StubCinemaScraper(Multikino, { ListingReads.pageFailed(down); Seq(film("Dune")) })
    stub.fetch() shouldBe Seq(film("Dune"))
    val (_, reads) = ListingReads.during(stub.fetch())
    reads.failed shouldBe Seq(down)
  }

  "CinemaScrapeRunner" should "land and archive a listing with a failed page as INCOMPLETE" in {
    val archive = new InMemoryScrapeArchiveRepository
    val runner = new CinemaScrapeRunner(DiscardingScrapeSink, tools.SpecClock.Pinned, scrapeArchive = archive, completeness = ListingCompletenessRecorder.none)
    val dayTwoDown = new StubCinemaScraper(Multikino,
      ListingPages.readEach("spec", Seq("day-1", "day-2"), identity[String])(day =>
        if day == "day-2" then throw down else film("Dune")).map(_._2))
    runner.run(dayTwoDown)
    archive.find(Multikino).flatMap(_.lastSuccess).map(_.listingComplete) shouldBe Some(false)

    runner.run(new StubCinemaScraper(KinoMuza, Seq(film("Anora"))))
    archive.find(KinoMuza).flatMap(_.lastSuccess).map(_.listingComplete) shouldBe Some(true)
  }

  it should "tell its completeness recorder why each landing was (in)complete" in {
    val told = scala.collection.mutable.ListBuffer.empty[(models.Cinema, ListingCompleteness)]
    val runner = new CinemaScrapeRunner(DiscardingScrapeSink, tools.SpecClock.Pinned, scrapeArchive = services.scrapes.ScrapeArchiveRepository.empty, completeness = (cinema, verdict) => { told += cinema -> verdict; () })
    runner.run(new StubCinemaScraper(Multikino, { ListingReads.pageFailed(down); Seq(film("Dune")) }))
    runner.run(new StubCinemaScraper(KinoMuza, Seq(film("Anora")), listingStructure = ListingStructure.Partial))
    runner.run(new StubCinemaScraper(models.KinoApollo, Seq(film("Alien"))))
    told.toSeq shouldBe Seq(Multikino -> ListingCompleteness.PageFailed, KinoMuza -> ListingCompleteness.ChunkIncomplete,
      models.KinoApollo -> ListingCompleteness.Complete)
  }

  "RetryingCinemaScraper and AdaptiveTimeoutScraper" should "carry a failed page through to the scrape's completeness" in {
    val pool = Executors.newCachedThreadPool()
    try {
      val inner = new StubCinemaScraper(Multikino, { ListingReads.pageFailed(down); Seq(film("Dune")) })
      val wrapped = new RetryingCinemaScraper(new AdaptiveTimeoutScraper(inner, new HostScrapeStats, pool), sleep = _ => ())
      wrapped.fetchWithSource().complete shouldBe false
    } finally pool.shutdown()
  }

  "ListingPages.walk" should "read page after page until the pages read say they end, each decided over pages already read" in {
    val asked = scala.collection.mutable.ListBuffer.empty[Int]
    val (pages, reads) = ListingReads.during(ListingPages.walk { number => asked += number; number }(_.size < 3))
    pages shouldBe Seq(1, 2, 3)
    asked.toList shouldBe List(1, 2, 3)
    reads.complete shouldBe true
  }

  it should "end at a later page that failed, the listing incomplete, and fail the scrape when page 1 did" in {
    val (pages, reads) = ListingReads.during(ListingPages.walk(number => if number == 2 then throw down else number)(_ => true))
    pages shouldBe Seq(1)
    reads.failed shouldBe Seq(down)
    an[IOException] should be thrownBy ListingReads.during(ListingPages.walk[Int](_ => throw down)(_ => true))
  }

  "ListingPages.walkWhole" should "read until the pages end, fail on any page failing, and fail a walk past its cap" in {
    ListingPages.walkWhole(5, "runaway")(identity)(_.size < 3) shouldBe Seq(1, 2, 3)
    an[IOException] should be thrownBy ListingPages.walkWhole(5, "runaway")(number => if number == 2 then throw down else number)(_ => true)
    the[IllegalStateException] thrownBy ListingPages.walkWhole(2, "runaway")(identity)(_ => true) should have message "runaway"
  }
}
