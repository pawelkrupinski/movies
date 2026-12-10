package clients.tools

import models.CinemaMovie
import org.scalatest.OptionValues

/** A capture-replay spec's `films`, each looked up by its title. */
trait FilmsByTitle { self: OptionValues =>
  protected def films: Seq[CinemaMovie]

  protected def film(title: String): CinemaMovie = films.find(_.movie.title == title).value
}
