package clients


import _root_.tools.TimeValue

/** How a TMDB response's fields read, wherever they are read — the client's parsers and the identity
 *  model's film record alike, so the two cannot drift on what a field means. */
object TmdbJson {

  /** The year of a TMDB `release_date` ("2019-05-01"), or `None` when it is missing, short or not a
   *  number — one malformed date leaves its film's year unknown, never fails the response. */
  def releaseYear(date: Option[String]): Option[Int] =
    date.filter(_.length >= 4).flatMap(d => d.take(4).toIntOption)

  /** The day of a TMDB `release_date` ("2019-05-01"), or `None` when it is missing or no whole date. */
  def releaseDate(date: Option[String]): Option[java.time.LocalDate] =
    date.filter(_.length >= 10).flatMap(d => TimeValue.of(java.time.LocalDate.parse(d.take(10))))

  val Director: Set[String] = Set("Director")
}
