package models

/** The venues of a city the lists users see hold (the web's cinema picker, filter and areas, and the JSON API's
 *  `/api/cinemas`, which iOS and Android read): every SCRAPED venue, always, and an UNSCRAPED one ([[UnscrapedVenues]])
 *  only while it has a showtime still to come. Its stored showtimes stay until they pass; when the last has, the venue
 *  drops from the lists by itself, and comes back when it gets a scraper (it is then no longer unscraped). */
final case class ListedVenues(cinemas: Seq[Cinema], areas: Seq[CinemaAreaGroup]) {
  def cinemaDisplayNames: Seq[String]    = cinemas.map(_.displayName)
  def cinemaPillMap: Map[String, String] = cinemas.map(c => c.displayName -> c.pillName).toMap
}

object ListedVenues {
  /** `showing`: the venues with a showtime still to come at the unit of work's `now`, read once by its caller. */
  def of(city: City, showing: Set[Cinema]): ListedVenues = of(city, UnscrapedVenues.names, showing)

  def of(city: City, unscraped: Set[String], showing: Set[Cinema]): ListedVenues =
    restrictedTo(city, cinema => !unscraped(cinema.displayName) || showing(cinema))

  /** `city`'s venues named in `names`: what a page handed its listed names reads its areas and seasons from. */
  def named(city: City, names: Seq[String]): ListedVenues = {
    val wanted = names.toSet
    restrictedTo(city, cinema => wanted(cinema.displayName))
  }

  private def restrictedTo(city: City, keep: Cinema => Boolean): ListedVenues =
    ListedVenues(
      city.cinemas.filter(keep),
      city.areas.map(g => g.copy(cinemas = g.cinemas.filter(keep))).filter(_.cinemas.nonEmpty))
}
