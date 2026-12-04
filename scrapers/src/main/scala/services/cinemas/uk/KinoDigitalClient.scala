package services.cinemas.uk

import java.net.URI
import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of Kino Digital (Rye, Hawkhurst), read off the API its site draws its film list from (`data/uk/roster.json`
 * primary `kinoDigital`, the venue's page `https://www.kinodigital.co.uk/<town>`): the venue's films, its sessions and the
 * site's CMS config for the Veezi site token the checkout links carry, three requests whatever the horizon. The sessions
 * answer is the venue's whole published programme (Rye and Hawkhurst to 2027-01-14, 2026-12-04), the very list the site's page
 * filters by day in the browser, so no day is asked for alone and no what's-on window cuts it short.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The API answered a direct
 * fetch (2026-12-04); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class KinoDigitalClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  private val town: String = base.substring(base.lastIndexOf('/') + 1)
  private val api:  String = { val uri = URI.create(base); s"${uri.getScheme}://${uri.getHost}/api" }

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val catalogue = HttpRead.page(http, s"$api/kino/$town/films")
    val sessions  = HttpRead.page(http, s"$api/kino/$town/sessions")
    val token     = KinoDigitalParser.siteToken(HttpRead.page(http, s"$api/cms/config"), town)
    KinoDigitalParser.films(catalogue, sessions, token, cinema, today)
  }
}
