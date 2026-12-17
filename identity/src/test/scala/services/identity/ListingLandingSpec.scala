package services.identity

import java.time.LocalDateTime

import models.{CinemaMovie, KinoApollo, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.ListingIntake.{Offer, Outcome}
import services.identity.vocabulary.ListingLanding
import services.identity.vocabulary.ListingLanding.{GuardWrite, ListingWrite, Read}
import services.movies.{ScrapeGuardState, ScrapeHealth, SingleCountryNormalizer}
import tools.Versioned
import tools.ThePoint.thePoint

/** A landing's decision as values: each write carries the version its decision read, a ledger that could not be read is
 *  judged fresh and never written, and a scrape that changes nothing writes nothing. */
class ListingLandingSpec extends AnyFlatSpec with Matchers {

  private val now = LocalDateTime.of(2026, 9, 26, 12, 0)

  private def film(title: String): CinemaMovie =
    CinemaMovie(Movie(title), KinoApollo, None, None, None, Nil, Nil, Seq(Showtime(now.plusDays(1), None)))

  private val known = Seq(film("Lalka"), film("Diuna"))

  private def land(read: Read, fresh: Seq[CinemaMovie], complete: Boolean = true) =
    ListingLanding.of(KinoApollo, read, Offer(fresh, complete, None, viaFallback = false), now,
      ScrapeHealth.MaxConsecutiveDepthRejections, SingleCountryNormalizer.titleNormalizer)

  "a healthy scrape of another listing" should "file it over the accepted row's version, and the moved guard over the ledger's" in {
    val fresh = Seq(film("Lalka"), film("Anora"))
    val read  = Read(Some(Versioned(ScrapeGuardState(sourceKey = Some("old")), 4L)), known, acceptedVersion = 7L)
    thePoint {
      land(read, fresh).listing shouldBe Some(ListingWrite(7L, fresh))
      land(read.copy(guard = Some(Versioned(ScrapeGuardState(sourceKey = Some("old"), depthRejections = 2), 4L))), fresh).guard shouldBe
        Some(GuardWrite(4L, ScrapeGuardState(sourceKey = Some("old"))))
    }
  }

  "rows stored before versions were kept" should "be filed over version 0" in {
    val read = Read(Some(Versioned(ScrapeGuardState.Fresh, 0L)), Nil, acceptedVersion = 0L)
    thePoint {
      land(read, known, complete = false).listing shouldBe Some(ListingWrite(0L, known))
      land(read, known, complete = false).guard shouldBe Some(GuardWrite(0L, ScrapeGuardState(breadthRejections = 1)))
    }
  }

  "a scrape that changes nothing" should "write nothing" in {
    val read = Read(Some(Versioned(ScrapeGuardState.Fresh, 3L)), known, acceptedVersion = 5L)
    val same = land(read, known)
    thePoint {
      same.verdict.outcome shouldBe Outcome.Replaced
      same.listing shouldBe None
      same.guard shouldBe None
    }
  }

  "a ledger that could not be read" should "be judged fresh and never written back over" in {
    val landing = land(Read(guard = None, known = Nil, acceptedVersion = 0L), known, complete = false)
    thePoint {
      landing.verdict.guard shouldBe ScrapeGuardState(breadthRejections = 1)
      landing.guard shouldBe None
      landing.listing shouldBe Some(ListingWrite(0L, known))
    }
  }
}
