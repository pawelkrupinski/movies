package tools

import controllers.{CinemaShowtimes, FilmSchedule}
import models.Cinema

/**
 * A corpus schedule re-seated on its first date at three cinemas whose slots carry the tag mix of a real wide release
 * (kinowo.net/poznan/movie/avengers-doomsday, 2026-12-22): 2D and 3D, subtitled and dubbed, and an unmarked 2D. The
 * Poznań fixture corpus has no film varying in two tag kinds at once, which the film page's tag pills (`_filmTagPills`)
 * need to show both rows. The third cinema screens only 3D NAP, so pressing DUB takes its whole group away.
 */
object TaggedFormatsFilm {

  /** The formats of the first two cinemas' slots, in order. */
  val Formats: List[String] = List("2D NAP", "2D DUB", "2D", "3D DUB", "3D NAP")

  /** The third cinema's only format. */
  val LoneFormat = "3D NAP"

  def apply(base: FilmSchedule): FilmSchedule = {
    val (date, cinemaShowtimes) = base.showings.head
    val slot    = cinemaShowtimes.head.showtimes.head
    def slots(formats: List[String]) = formats.zipWithIndex.map { (format, i) =>
      slot.copy(dateTime = slot.dateTime.plusMinutes(10L * i), format = format.split(' ').toList.filter(_.nonEmpty))
    }
    val cinemas = Cinema.all.distinct.take(3)
    base.copy(showings = Seq(date -> List(
      CinemaShowtimes(cinemas(0), slots(Formats)),
      CinemaShowtimes(cinemas(1), slots(Formats)),
      CinemaShowtimes(cinemas(2), slots(List(LoneFormat))))))
  }
}
