package services.identitymodel

import java.time.{Duration, LocalDateTime}

import models.{CinemaMovie, Helios, Movie, Showtime}
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer

/** The Helios listings, the retention window and the instants the model's bookkeeping specs build their inputs from. */
object ListingFixtures {
  val normalizer = SingleCountryNormalizer.titleNormalizer
  private val show = Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None)
  /** Helios's `Film n`, billed on one day. */
  def listing(n: Int): Listing = Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None,
    Some(s"https://example.org/helios/$n"), None, Nil, Nil, Seq(show)), normalizer)

  val window: Duration = Duration.ofDays(7)
  val now: Long        = 30L * 86400000L
  def daysAgo(days: Long): Long = now - days * 86400000L
}
