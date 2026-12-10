package clients.tools

import models.CinemaMovie

/** A replay spec's fetched `results`, each by its title. */
trait ResultsByTitle {
  protected def results: Seq[CinemaMovie]

  protected lazy val byTitle: Map[String, CinemaMovie] = results.map(cm => cm.movie.title -> cm).toMap
}

/** [[ResultsByTitle]] of a venue client whose film pages the spec reads: `detailFor` a film is what the client's `fetchFilmDetail`
 *  makes of the film page its listing names. */
trait ResultsAndDetailsByTitle[C <: services.cinemas.common.CinemaScraper & services.cinemas.common.DetailEnricher] extends ResultsByTitle {
  self: org.scalatest.Assertions =>
  protected def client: C

  protected def detailFor(title: String): services.cinemas.common.FilmDetail =
    client.fetchFilmDetail(byTitle(title).filmUrl.getOrElse(fail(s"no filmUrl for $title"))).getOrElse(fail(s"no detail for $title"))
}
