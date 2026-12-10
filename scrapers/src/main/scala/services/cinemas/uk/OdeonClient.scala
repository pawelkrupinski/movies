package services.cinemas.uk

import java.time.LocalDate

import models.Cinema
import tools.HttpFetch

/** One Odeon venue over Vista's `WSVistaWebClient` ocapi — Cloudflare-gated on egress IP, so production injects the
 *  residential-proxy `http` (see [[VistaClient]]). `OdeonVenueMapSpec` holds its wired `siteId`s against
 *  `docs/venue-maps/ODEON-VENUE-MAP.tsv`. */
final class OdeonClient(http: HttpFetch, site: VistaSiteId, venue: Cinema, bearer: VistaBearer, today: => LocalDate)
  extends VistaClient(OdeonParser, new VistaOcapi(VistaChain.Odeon, http, bearer), site, venue, today)
