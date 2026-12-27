package services.cinemas.common

/**
 * What reads a venue's film pages, as an explicit answer rather than a type to test for: a client that reads its own
 * films' pages ([[DetailEnricher]]) answers itself, a scraper that reads none answers None ([[CinemaScraper]]'s
 * default), and every wrapper carries its delegate's answer ([[DelegatingCinemaScraper]]).
 *
 * WHY a member. The worker used to find the readers among its scrapers BY TYPE (`case de: DetailEnricher`), so a
 * wrapper around a reading client -- 541ae392ef's fallback chain in front of KinoSfinksClient -- was no reader, and
 * every listing of the venue lost its director, year and running time with nothing failing (Identity takes #1269).
 * As a member it is forwarded like every other answer, and `DecoratorTransparencySpec` holds each decorator to it.
 */
trait VenueFilmPages {
  def filmPageReader: Option[DetailEnricher]
}
