package services.identitymodel

import java.time.{Duration, LocalDateTime}

import models.{CinemaMovie, Helios, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ListingRetention
import services.identity.ListingRetention.Departed
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer

/** What a take-up resumes of the stored departed listings, decided over the values read: no store, history or clock. */
class ListingResumptionSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val show       = Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None)
  private def listing(n: Int): Listing = Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None,
    Some(s"https://example.org/helios/$n"), None, Nil, Nil, Seq(show)), normalizer)

  private val window = Duration.ofDays(7)
  private val now    = 30L * 86400000L
  private def daysAgo(days: Long) = now - days * 86400000L

  "a take-up" should "resume the departed listings within the window, not billed, and leave a store that holds just those" in {
    val stored  = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), daysAgo(3)))
    ListingRetainer.resumption(written = true, stored, present = Seq(listing(3)), now, window) shouldBe
      ListingRetainer.Resumption(stored, Set.empty, aged = 0, rewrite = false)
  }

  it should "rewrite the store when a listing aged past the window or is billed again" in {
    val stored  = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), daysAgo(9)), Departed(listing(3), daysAgo(1)))
    val resumed = ListingRetainer.resumption(written = true, stored, present = Seq(listing(3)), now, window)
    resumed.live shouldBe Seq(Departed(listing(1), daysAgo(2)))
    resumed.aged shouldBe 1
    resumed.rewrite shouldBe true
  }

  it should "date the history's undated listings now, and write them, when the store was never written" in {
    val resumed = ListingRetainer.resumption(written = false, Seq(Departed(listing(1), ListingRetention.Unknown)), Nil, now, window)
    resumed.live shouldBe Seq(Departed(listing(1), now))
    resumed.rewrite shouldBe true
  }
}
