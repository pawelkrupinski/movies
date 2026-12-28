package services.cinemas.common

import services.closure.ClosureCandidate

/** Which cover each scraped venue gets for the closure sweep: decided here from the scrapers, so the wiring only supplies
 *  the one fact it owns (who has a fallback feed). */
object ClosureCovers {
  /** The names of the venues whose ONLY scraper reads Filmweb's listing: served by Filmweb by design, not as a fallback. */
  def filmwebOnlyNames(scrapers: Seq[CinemaScraper]): Set[String] =
    scrapers.groupBy(_.cinema).collect {
      case (cinema, own) if own.nonEmpty && own.forall(_.listingFeed == ListingFeed.Filmweb) => cinema.displayName
    }.toSet

  /** Every scraper's venue as a candidate: a fallback feed first, else Filmweb-only, else its primary page alone. */
  def candidates(scrapers: Seq[CinemaScraper], hasFallback: CinemaScraper => Boolean): Seq[ClosureCandidate] = {
    val filmwebOnly = filmwebOnlyNames(scrapers)
    scrapers.map { s =>
      val candidate =
        if hasFallback(s) then ClosureCandidate.withFallback
        else if filmwebOnly(s.cinema.displayName) then ClosureCandidate.filmwebOnly
        else ClosureCandidate.primaryAlone
      candidate(s.cinema, s.sourceUrl)
    }
  }
}
