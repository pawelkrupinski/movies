package services.identity.adapters

import java.time.LocalDateTime

import models.{Cinema, CinemaMovie, Movie, Showtime}

/** A film as a venue's scrape lists it, on its own page, for one showing. */
object OneShowing {
  def of(cinema: Cinema, title: String, year: Option[Int] = None): CinemaMovie =
    CinemaMovie(Movie(title, releaseYear = year), cinema, None, Some(s"${cinema.displayName}/$title"), None, Nil, Nil,
      Seq(Showtime(LocalDateTime.of(2026, 10, 1, 18, 0), None)))
}
