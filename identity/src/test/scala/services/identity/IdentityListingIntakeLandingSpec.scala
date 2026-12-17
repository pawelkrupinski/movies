package services.identity

import tools.SpecTimeouts

import models.{ArchivedScrape, Cinema, CinemaMovie, Helios, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.InMemoryScrapeArchiveRepository
import tools.Versioned

import scala.util.{Failure, Try}

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import tools.ThePoint.thePoint

/** A cut-over country's scrapes land through the intake one venue at a time per venue, never one at
 *  a time for the whole country — a US scrape walk is 4,462 venues of round-trips — and a scrape the
 *  intake keeps costs no second read of the listing it already holds. */
class IdentityListingIntakeLandingSpec extends AnyFlatSpec with Matchers with ListingIntakeFixture {

  private def listing(cinema: Cinema, titles: String*): Seq[CinemaMovie] =
    titles.map(film(cinema, _, 0))

  /** The accepted listings, `onFind` run before each read of one. */
  private final class WatchedArchive(onFind: Cinema => Unit) extends InMemoryScrapeArchiveRepository {
    override def readVersioned(cinema: Cinema): Try[Versioned[Option[ArchivedScrape]]] = { onFind(cinema); super.readVersioned(cinema) }
  }

  private def land(intake: IdentityListingIntake, cinema: Cinema, films: Seq[CinemaMovie]): Unit = {
    intake.recordCinemaScrape(cinema, films, listingIsComplete = true, sourceKey = None, viaFallback = false); ()
  }

  "scrapes of different venues" should "land side by side" in {
    val bothReading = new CyclicBarrier(2)
    val landing     = new java.util.concurrent.atomic.AtomicBoolean(true)
    // Each venue's landing waits, mid-read, for the other's: landed one at a time, the second never arrives.
    val accepted = new WatchedArchive(_ => if (landing.get) { bothReading.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); () })
    val target   = intakeOver(accepted)
    val pool     = Executors.newFixedThreadPool(2)
    try Seq(Multikino -> listing(Multikino, "Lalka"), Helios -> listing(Helios, "Diuna"))
      .map { case (cinema, films) => pool.submit[Unit](() => land(target, cinema, films)) }
      .foreach(_.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    finally { pool.shutdownNow(); () }
    landing.set(false)
    thePoint {
      target.listingOf(Multikino).map(_.movie.title) shouldBe Seq("Lalka")
      target.listingOf(Helios).map(_.movie.title) shouldBe Seq("Diuna")
    }
  }

  "a scrape the intake keeps" should "read the venue's accepted listing once, and publish it" in {
    val reads     = new AtomicInteger()
    val published = new java.util.concurrent.ConcurrentLinkedQueue[Seq[String]]()
    val accepted  = new WatchedArchive(_ => { reads.incrementAndGet(); () })
    val target    = intakeOver(accepted, published = (_, films) => { published.add(films.map(_.movie.title)); () })
    land(target, Multikino, listing(Multikino, "Lalka", "Diuna"))
    reads.set(0)
    land(target, Multikino, listing(Multikino, "Lalka", "Diuna"))
    reads.get shouldBe 1
    import scala.jdk.CollectionConverters._
    thePoint {
      published.asScala.toSeq shouldBe Seq(Seq("Lalka", "Diuna"), Seq("Lalka", "Diuna"))
    }
  }

  "a scrape landing while the venue's accepted listing cannot be read" should "leave that listing alone" in {
    val full     = listing(Multikino, (1 to 30).map(n => s"Film $n")*)
    val shrunk   = listing(Multikino, "Film 1")
    val failing  = new java.util.concurrent.atomic.AtomicBoolean(false)
    // Fails as the Mongo store does: the read says so, rather than answering as if the row were absent.
    val accepted = new InMemoryScrapeArchiveRepository {
      override def readVersioned(cinema: Cinema): Try[Versioned[Option[ArchivedScrape]]] =
        if (failing.get) Failure(new RuntimeException("accepted listing unreadable")) else super.readVersioned(cinema)
    }
    // The old path's archive holds the shrunken scrape the depth guard held back from the accepted listing.
    val archive  = new InMemoryScrapeArchiveRepository
    archive.record(models.ScrapeAttempt(Multikino, None, clock.instant(), listingComplete = true, shrunk))
    val target   = intakeOver(accepted, archive)
    land(target, Multikino, full)
    land(target, Multikino, shrunk)
    withClue("positive control — readable, the depth guard holds the shrunken scrape back: ") {
      target.listingOf(Multikino) should have size 30
    }

    failing.set(true)
    land(target, Multikino, listing(Multikino, "Film 1", "Film 2"))
    failing.set(false)
    thePoint {
      withClue("an unread accepted listing is not an absent one — judged against the archive's copy instead, " +
               "the shrunken scrape replaced it: ") {
        target.listingOf(Multikino) should have size 30
      }
    }
  }
}
