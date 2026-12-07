package models

import java.time.LocalDate

/** A venue nothing scrapes: its only source was retired, or it has none yet. It stays on the roster with the
 *  listings it stored, until its showtimes pass ([[ListedVenues]]). */
final case class UnscrapedVenue(country: String, venue: String, source: String, since: LocalDate, why: String)

/** THE LIST of every unscraped venue, all countries -- the venues whose scraper is `awaitingSource`
 *  (`services.cinemas.common.CinemaScraper`). Checked in as `unscraped-venues.tsv` (country, venue, retired source,
 *  since, why), and held equal to the scrape catalog's own answer by `CinemaScraperCatalogSpec`: a venue that gets a
 *  scraper, or loses its source, fails that spec until the file is regenerated (`UNSCRAPED_VENUES_REGEN=1`). A venue
 *  stays listed HERE after it drops from the lists users see; it leaves this file only by getting a scraper. */
object UnscrapedVenues {
  private val Table = "unscraped-venues.tsv"

  val all: Seq[UnscrapedVenue] = GeneratedTable.rows(Table).map {
    case Seq(country, venue, source, since, why) => UnscrapedVenue(country, venue, source, LocalDate.parse(since), why)
    case row => throw new IllegalStateException(s"$Table: a row of ${row.size} cells, not 5: ${row.mkString(" | ")}")
  }

  val names: Set[String] = all.map(_.venue).toSet
}
