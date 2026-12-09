package clients.tools

import models.CinemaMovie

/** A replay spec's fetched `results`, each by its title. */
trait ResultsByTitle {
  protected def results: Seq[CinemaMovie]

  protected lazy val byTitle: Map[String, CinemaMovie] = results.map(cm => cm.movie.title -> cm).toMap
}
