package services.cinemas.us

import java.time.LocalDate

import models.Cinema
import services.cinemas.common.{GatsbyBoxOfficeClient, GatsbyBoxOfficeParser}
import tools.HttpFetch

/** Builds the US brands' venues (Showcase, Landmark) on the Webedia Gatsby platform: their market reads MPA certificates, and
 *  the brand's release date as an upper bound on the year, never the year. */
final class UsWebediaClients(http: HttpFetch) {
  def client(baseUrl: String, venue: UsChainVenues.WebediaVenue, cinema: Cinema, today: => LocalDate): GatsbyBoxOfficeClient =
    new GatsbyBoxOfficeClient(http, baseUrl, venue.theaterId, cinema,
      timeZone = venue.zoneId, venuePath = Some(venue.venuePath), today = today, market = GatsbyBoxOfficeParser.Market.Us)
}
