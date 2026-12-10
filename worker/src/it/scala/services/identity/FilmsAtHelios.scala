package services.identity

import models.{CinemaMovie, Helios, Movie, Showtime}
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer

import java.time.LocalDateTime

/** "Film 0", "Film 1", ... at Helios, each on its own page for one showing: a corpus of `count` listings to weigh a structure by. */
object FilmsAtHelios {
  private val Showing = Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None)

  def listings(count: Int): Seq[Listing] = (0 until count).map(n => Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None,
    Some(s"https://helios.pl/film/$n"), None, Nil, Nil, Seq(Showing)), SingleCountryNormalizer.titleNormalizer))
}
