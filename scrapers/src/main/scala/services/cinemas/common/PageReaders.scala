package services.cinemas.common

import models.Cinema

/**
 * Which reader reads a listing's detail page. A page is its SOURCE's, not its venue's: a market-wide reader's page
 * ([[PageReader.sharesPage]]: a Flicks or Picturehouse film page) is read by that market's reader whichever venue's
 * listing links it, and only any other page by the venue's own client. The market readers are registered per market
 * whatever venue reads what ([[services.cinemas.CinemaScraperCatalog.pageReaders]]), so a listing recorded or kept while
 * its venue read Flicks keeps the Flicks page's facts after the venue, or every venue of the market, moved off Flicks.
 */
final class PageReaders(readers: Seq[PageReader]) {
  private val ofVenue: Map[Cinema, PageReader] = readers.flatMap(r => r.ownVenue.map(_ -> r)).toMap
  private val markets: Seq[PageReader]          = readers.filter(_.ownVenue.isEmpty)

  /** The market-wide reader whose page `page` is. */
  def market(page: String): Option[PageReader] = markets.find(_.sharesPage(page))

  def of(cinema: Cinema, page: String): Option[PageReader] = market(page).orElse(ofVenue.get(cinema))
}
