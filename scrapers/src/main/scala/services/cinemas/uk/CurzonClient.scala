package services.cinemas.uk

import java.time.LocalDate

import models.Cinema

/** One Curzon venue (a `siteId` such as `SOH1`) over its Vista `digital-api.curzon.com` ocapi: the same API, token and
 *  per-day plan as Odeon's ([[VistaClient]]), probed 2026-12-03 — `film-screening-dates` names every day on sale (to
 *  2027-06-05, the Met Opera's Parsifal, for most venues), each day is one `showtimes/by-business-date` call. Its
 *  `source` is the estate's shared answer ([[CurzonSharedOcapi]]), of which the client reads its own venue's rows. */
final class CurzonClient(source: VistaSource, site: VistaSiteId, venue: Cinema, today: => LocalDate)
  extends VistaClient(CurzonParser, source, site, venue, today)
