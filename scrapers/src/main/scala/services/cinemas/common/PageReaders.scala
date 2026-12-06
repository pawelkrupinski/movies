package services.cinemas.common

import models.Cinema

/**
 * Which enricher reads a listing's detail page. A page is its SOURCE's, not its venue's: a market-wide reader's page
 * ([[DetailEnricher.sharesPage]]: a Flicks film page) is read by that reader whichever venue's listing links it, and only
 * any other page by the venue's own enricher. A listing recorded or kept while its venue read Flicks keeps the Flicks
 * page's facts after the venue moves to its own site (Grosvenor Glasgow to Indy, QFT Belfast to its own site,
 * 2026-12-05): the venue's new client reads no Flicks page, so keying by venue alone made a replay of recorded listings
 * depend on today's roster.
 */
final class PageReaders(enrichers: Seq[DetailEnricher]) {
  private val ofVenue: Map[Cinema, DetailEnricher] = enrichers.map(e => e.cinema -> e).toMap
  // one per group: every venue's reader of a market-wide group reads the same page alike
  private val shared: Seq[DetailEnricher] = enrichers.filter(_.pagesSharedAcrossVenues).distinctBy(_.detailGroup)

  def of(cinema: Cinema, page: String): Option[DetailEnricher] = shared.find(_.sharesPage(page)).orElse(ofVenue.get(cinema))
}
