package services.cinemas.uk

import java.time.LocalDate

import models.Cinema
import tools.HttpFetch

/** One Curzon venue over its Vista `digital-api.curzon.com` ocapi (a `siteId` such as `SOH1`): the same API, token and
 *  per-day plan as Odeon's ([[VistaClient]]), probed 2026-12-03 — `film-screening-dates` names every day on sale (to
 *  2027-06-05, the Met Opera's Parsifal, for most venues), each day is one `showtimes/by-business-date` call. */
final class CurzonClient(http: HttpFetch, site: String, venue: Cinema, bearer: VistaBearer, today: => LocalDate)
  extends VistaClient(CurzonParser, http, site, venue, bearer, today)
