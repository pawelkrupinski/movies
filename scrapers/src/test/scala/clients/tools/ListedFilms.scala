package clients.tools

import java.time.LocalDate
import java.util.Locale

import models.CinemaMovie
import org.scalatest.Assertions.fail

/** What a whole fetch lists, as the capture-replay specs ask it. */
object ListedFilms {
  extension (films: Seq[CinemaMovie]) {

    /** The first film whose title holds `lowerCaseFragment`, whatever case the site prints it in; the spec fails naming the titles when none does. */
    def titledLike(lowerCaseFragment: String): CinemaMovie = films.find(_.movie.title.toLowerCase(Locale.ROOT).contains(lowerCaseFragment))
      .getOrElse(fail(s"no film titled like '$lowerCaseFragment' in ${films.map(_.movie.title)}"))

    /** The film of exactly this title; the spec fails naming the titles when none has it. */
    def titled(title: String): CinemaMovie =
      films.find(_.movie.title == title).getOrElse(fail(s"no '$title' in ${films.map(_.movie.title)}"))

    /** Every day any film shows, in order. */
    def days: Seq[LocalDate] = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

    /** The first day any film shows. */
    def firstDay: LocalDate = days.head

    /** Each distinct pair of production year and upper bound the films carry: `Seq(None -> None)` when the source prints none. */
    def productionYears: Seq[(Option[Int], Option[Int])] = films.map(_.movie).map(m => m.releaseYear -> m.releaseYearUpperBound).distinct
  }
}
