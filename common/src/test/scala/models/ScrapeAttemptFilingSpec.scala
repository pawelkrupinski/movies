package models

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ScrapeAttemptFilingSpec extends AnyFlatSpec with Matchers {
  private val at     = Instant.parse("2026-12-03T10:00:00Z")
  private val cinema = Cinema.byDisplayName.values.head

  "ScrapeAttempt.filing" should "file an attempt with films as a listing" in {
    val films = Seq(CinemaMovie(Movie("A"), Multikino, None, None, None, Seq.empty, Seq.empty, Seq.empty))
    ScrapeAttempt(cinema, None, at, listingComplete = false, films = films).filing shouldBe
      Left(SuccessfulScrape(at, listingComplete = false, films))
  }

  it should "file an empty attempt as a barren marker, keeping the no-schedule note and source key" in {
    ScrapeAttempt(cinema, None, at, true, Seq.empty, emptyListing = EmptyListing.NoScheduleListed, sourceKey = Some("k")).filing shouldBe
      Right(BarrenAttempt(at, ScrapeOutcome.Empty, None, emptyListing = EmptyListing.NoScheduleListed, sourceKey = Some("k")))
  }

  it should "file a failed attempt as barren with its error, never as a no-schedule one" in {
    ScrapeAttempt(cinema, None, at, true, Seq.empty, error = Some("boom"), emptyListing = EmptyListing.NoScheduleListed).filing shouldBe
      Right(BarrenAttempt(at, ScrapeOutcome.Failed, Some("boom"), emptyListing = EmptyListing.Unvouched, sourceKey = None))
  }
}
