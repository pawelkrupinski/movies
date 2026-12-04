package services.cinemas.common

import models.Cinema

/** Which [[DetailEnricher]] reads a listing's page: its venue's one that [[DetailEnricher.reads]] the page. A venue may
 *  have two -- its own client and the reader kept for the pages of a source it moved off
 *  (`CinemaScraperCatalog.detailReaders`) -- and a page is read by the one it belongs to, or by none. */
final class PageReaders(enrichers: Seq[DetailEnricher]) {
  private val byCinema: Map[Cinema, Seq[DetailEnricher]] = enrichers.groupBy(_.cinema)

  def of(cinema: Cinema, page: String): Option[DetailEnricher] = byCinema.getOrElse(cinema, Nil).find(_.reads(page))
}
