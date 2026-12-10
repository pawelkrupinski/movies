package services.venuepages

import models.EnrichmentUptimeService
import services.UptimeRecorder
import services.cinemas.common.{DetailEnricher, DetailFetchOutcome}

/** Every venue page a task reads ([[VenuePageReader]]), recorded on /uptime: a read page is a success, a failed or gone
 *  one a failure — under the cinema's own "<cinema>|enrichment" row, or the network-level service a chain names. */
final class RecordedPageReader(reader: VenuePageReader, uptime: UptimeRecorder) {

  /** `page` of `enricher`'s venue read, and recorded under `label` (what the failure names: a film, a page). */
  def read(enricher: DetailEnricher, page: String, label: String): VenuePageRead = {
    val read    = reader.read(enricher, page)
    val service = enricher.enrichmentServiceOverride.getOrElse(EnrichmentUptimeService.forCinema(enricher.cinema.displayName))
    // Kept clock-reads row (RecordedPageReader.read, 2): the 2 reads are the arms of one fold (success or failure, never both), so one
    // read runs; an `at` for the arms would mean adding it to UptimeRecorder across its ~21 call sites.
    RecordedPageReader.failureOf(read.outcome, label).fold(uptime.recordSuccess(service))(uptime.recordFailure(service, _))
    read
  }
}

object RecordedPageReader {
  /** What the uptime hears of a read: None for a success, else the failure's wording. */
  def failureOf(outcome: DetailFetchOutcome, label: String): Option[String] = outcome match {
    case DetailFetchOutcome.Fetched(_) => None
    case DetailFetchOutcome.Failed     => Some(s"detail fetch returned nothing for $label")
    case DetailFetchOutcome.Gone(code) => Some(s"detail page gone (HTTP $code) for $label")
  }
}
