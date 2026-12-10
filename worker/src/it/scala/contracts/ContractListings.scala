package services.contracts

import models.*
import services.identity.ModelRead
import services.movies.SingleCountryNormalizer

import java.time.LocalDateTime

/** The one-showtime Multikino listing the listing-store contracts store, read through the identity model as production reads it. */
object ContractListings {
  def listing(title: String) = ModelRead.corpus(Seq(Multikino -> Seq(CinemaMovie(Movie(title), Multikino, None,
    Some(s"${Multikino.displayName}/$title"), None, Nil, Nil, Seq(Showtime(LocalDateTime.of(2026, 10, 1, 18, 0), None))))),
    SingleCountryNormalizer.titleNormalizer).head
}
