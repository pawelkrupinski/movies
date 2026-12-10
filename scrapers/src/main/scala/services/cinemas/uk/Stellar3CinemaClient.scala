package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * A cinema on the Stellar3 box office of the States of Guernsey's venues (`data/uk/roster.json` primary `stellar3Cinema`: the Beau
 * Sejour Leisure Centre's cinema, `https://sogscuba.gov.gg/stellar3`, screen `Beau Cinema`): the booking app's own event search is one
 * JSON POST that answers every show on sale with its time, certificate and the venue's write-up ([[Stellar3CinemaParser]]), so a
 * scrape is that one request. The call's `actionsec` is a constant of the app's own script, not a session.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class Stellar3CinemaClient(
  source: HttpFetch,
  origin: String,
  screen: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    Stellar3CinemaParser.films(HttpRead.postPage(http, base + Stellar3CinemaClient.ApiCall, Stellar3CinemaClient.EventSearch), screen, cinema, today)
}

object Stellar3CinemaClient {
  val ApiCall = "/stellar3_cruds/crudS3Api.php"

  /** The app's event search: every active show on sale on the internet from today, for [[services.cinemas.common.ScrapeHorizon.MaxDays]] days. */
  val EventSearch: String =
    s"""{"action":"allEventSearch","actionsec":"a123b76860a82d8c216db04cf5f0e786d533d4bd07b18a1f0f6aeb72481152d1","fromDate":null,"daysIncluded":${services.cinemas.common.ScrapeHorizon.MaxDays},"internet":true,"active":true}"""
}
