package services.cinemas.pl

import java.time.LocalDateTime

import models.*
import services.cinemas.common.SlotsToMovies

/**
 * A screening as either iKsoris reader finds it, and the films both make of them: the STARTER skin's JSON calendar
 * ([[IksorisCalendarClient]]) states a synopsis, the day-by-day repertoire pages ([[IksorisRepertoireClient]]) a runtime
 * and a poster; a fact a reader's source does not state stays `None`.
 */
private[pl] object IksorisSlots {

  final case class Slot(
    title:    String,
    rawTitle: String,
    dateTime: LocalDateTime,
    booking:  Option[String],
    format:   List[String],
    synopsis: Option[String] = None,
    runtime:  Option[Int]    = None,
    poster:   Option[String] = None
  )

  /** The slots grouped into films by their cleaned title, each film taking the first synopsis, runtime and poster its screenings state. */
  def films(slots: Seq[Slot], cinema: Cinema): Seq[CinemaMovie] =
    SlotsToMovies.fold(slots, _.title, slot => Showtime(slot.dateTime, slot.booking, None, slot.format)) { (title, group, showtimes) =>
      CinemaMovie(
        movie     = Movie(
          title          = title,
          runtimeMinutes = group.flatMap(_.runtime).headOption,
          rawTitle       = Some(group.first.rawTitle).filter(_ != title)
        ),
        cinema    = cinema,
        posterUrl = group.flatMap(_.poster).headOption,
        synopsis  = group.flatMap(_.synopsis).headOption,
        showtimes = showtimes
      )
    }
}
