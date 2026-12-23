package services.cinemas.common

import java.time.LocalDateTime

import models.*

/** A screening of a film page that lists its days: its time and booking link, in no format ([[BookedSlot.oneFilm]]). */
private[cinemas] final case class BookedSlot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
  def format: List[String] = Nil
}

private[cinemas] object BookedSlot {

  /** The one film a page of its own lists: `slots` (any booked screening) folded under `title` into the film `build` makes of its showtimes, none with no slot. */
  def oneFilm[S <: BookedScreening](slots: Seq[S], title: String)(build: Seq[Showtime] => CinemaMovie): Option[CinemaMovie] =
    SlotsToMovies.fold(slots, _ => title, _.showtime)((_, _, showtimes) => build(showtimes)).headOption
}
