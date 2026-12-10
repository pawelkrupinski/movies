package services.identity.adapters

import models.{CinemaMovie, KinoApollo, Movie}
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer.titleNormalizer

/** Kino Apollo's listing of "Dune": nothing but the title and its film page. */
object DuneAtKinoApollo {
  def listing(page: String): Listing = Listing.of(KinoApollo, CinemaMovie(Movie("Dune"), KinoApollo, posterUrl = None, filmUrl = Some(page),
    synopsis = None, cast = Seq.empty, director = Seq.empty, showtimes = Nil), titleNormalizer)
}
