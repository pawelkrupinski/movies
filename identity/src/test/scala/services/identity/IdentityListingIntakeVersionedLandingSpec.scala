package services.identity

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import scala.util.Try

import models.{ArchivedScrape, Cinema, CinemaMovie, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryScrapeGuardLedger, ListingIntakeMetrics, ScrapeGuardLedger, ScrapeGuardState}
import services.scrapes.InMemoryScrapeArchiveRepository
import tools.{SpecTimeouts, Versioned, VersionedWrite}
import tools.ThePoint.thePoint

/** Two scrapes of ONE venue land with no lock between them: each reads the venue's guard ledger entry and accepted listing,
 *  decides, and writes each only while it is still at the version it read -- so a landing that lost the race decides again
 *  over the other's, and neither's write is lost. The races are forced, never timed: a barrier holds each landing between
 *  its read and its write until the other has read too. */
class IdentityListingIntakeVersionedLandingSpec extends AnyFlatSpec with Matchers with ListingIntakeFixture {

  private def listing(titles: String*): Seq[CinemaMovie] = titles.map(film(Multikino, _, 0))

  private def land(intake: IdentityListingIntake, films: Seq[CinemaMovie], complete: Boolean = true): Unit = {
    intake.recordCinemaScrape(Multikino, films, listingIsComplete = complete, sourceKey = None, viaFallback = false); ()
  }

  /** `inner`, each of the first `racers` reads held at a barrier until all of them have read. */
  private final class RacingLedger(inner: ScrapeGuardLedger, racers: Int) extends ScrapeGuardLedger {
    private val barrier = new CyclicBarrier(racers)
    private val reads   = new AtomicInteger
    def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]] = {
      val seen = inner.read(cinema)
      if (reads.incrementAndGet() <= racers) { barrier.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); () }
      seen
    }
    def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite = inner.putIf(cinema, expected, state)
  }

  /** In-memory accepted listings whose first `racers` reads wait at a barrier for each other. */
  private final class RacingArchive(racers: Int) extends InMemoryScrapeArchiveRepository {
    private val barrier = new CyclicBarrier(racers)
    private val reads   = new AtomicInteger
    override def readVersioned(cinema: Cinema): Try[Versioned[Option[ArchivedScrape]]] = {
      val seen = super.readVersioned(cinema)
      if (reads.incrementAndGet() <= racers) { barrier.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); () }
      seen
    }
  }

  private def together(landings: (() => Unit)*): Unit = {
    val pool = Executors.newFixedThreadPool(landings.size)
    try landings.map(landing => pool.submit[Unit](() => landing())).foreach(_.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    finally { pool.shutdownNow(); () }
  }

  private def intake(accepted: InMemoryScrapeArchiveRepository, guards: ScrapeGuardLedger,
                     published: (Cinema, Seq[CinemaMovie]) => Unit = (_, _) => ()) =
    { val arch = new InMemoryScrapeArchiveRepository; new IdentityListingIntake(accepted, arch, new services.identity.ScrapeLanding(accepted, arch, guards, normalizer, 3, ListingIntakeMetrics.noop), normalizer, clock, published) }

  "two thin scrapes of one venue, each read before either wrote" should "both count against the depth guard" in {
    val ledger   = new InMemoryScrapeGuardLedger
    val accepted = new InMemoryScrapeArchiveRepository
    val seeding  = intake(accepted, ledger)
    land(seeding, listing((1 to 30).map(n => s"Film $n")*))
    val racing   = intake(accepted, new RacingLedger(ledger, racers = 2))

    thePoint {
      together(() => land(racing, listing("Film 1")), () => land(racing, listing("Film 2")))

      // Each landing is a rejection the guard counts: written over each other's, the second would leave 1.
      ledger.get(Multikino).map(_.depthRejections) shouldBe Some(2)
      racing.listingOf(Multikino) should have size 30
    }
  }

  "two healthy scrapes of one venue, each read before either wrote" should "both file their listing, one after the other" in {
    val accepted  = new RacingArchive(racers = 2)
    val published = new java.util.concurrent.ConcurrentLinkedQueue[Seq[String]]
    val target    = intake(accepted, new InMemoryScrapeGuardLedger, (_, films) => { published.add(films.map(_.movie.title)); () })

    thePoint {
      together(() => land(target, listing("Lalka")), () => land(target, listing("Diuna")))

      // The loser read the empty row, decided and found it taken: it decided again over the winner's listing and filed over it.
      accepted.readVersioned(Multikino).get.version shouldBe 2L
      published.size shouldBe 2
      target.listingOf(Multikino) should have size 1
    }
  }

  "a landing whose listing was filed but whose guard write failed" should "be repaired by the venue's next scrape of the same listing" in {
    val inner      = new InMemoryScrapeGuardLedger
    val failures   = new AtomicInteger(1)
    val ledger     = new ScrapeGuardLedger {
      def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]] = inner.read(cinema)
      def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite =
        if (failures.getAndDecrement() > 0) VersionedWrite.Failed else inner.putIf(cinema, expected, state)
    }
    val accepted   = new InMemoryScrapeArchiveRepository
    val target     = intake(accepted, ledger)

    // An incomplete first scrape: the listing is filed and the breadth guard counts a rejection beside it.
    thePoint {
      land(target, listing("Lalka"), complete = false)
      target.listingOf(Multikino).map(_.movie.title) shouldBe Seq("Lalka")
      inner.get(Multikino) shouldBe Some(ScrapeGuardState.Fresh)

      land(target, listing("Lalka"), complete = false)
      inner.get(Multikino).map(_.breadthRejections) shouldBe Some(1)
      // The repair filed no second listing: it only wrote the guard.
      accepted.readVersioned(Multikino).get.version shouldBe 1L
    }
  }

  "a landing that every attempt finds moved" should "file nothing and leave the next scrape to decide" in {
    val inner  = new InMemoryScrapeGuardLedger
    val ledger = new ScrapeGuardLedger {
      def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]] = inner.read(cinema)
      def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite = VersionedWrite.Moved
    }
    val published = new AtomicInteger
    val accepted  = new InMemoryScrapeArchiveRepository
    val target    = intake(accepted, ledger, (_, _) => { published.incrementAndGet(); () })

    thePoint {
      land(target, listing("Lalka"), complete = false)

      published.get shouldBe 0
      // The first attempt filed the listing; the later ones found it already there and filed nothing more.
      accepted.readVersioned(Multikino).get.version shouldBe 1L
    }
  }
}
