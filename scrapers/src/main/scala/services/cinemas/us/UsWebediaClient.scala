package services.cinemas.us

import java.time.LocalDate

import models.Cinema
import services.cinemas.common.{GatsbyBoxOfficeClient, GatsbyBoxOfficeParser}
import tools.HttpFetch

/** A US brand's venue on the Webedia Gatsby platform (Showcase, Landmark): the market reads MPA certificates, and the brand's
 *  release date as an upper bound on the year, never the year. */
object UsWebediaClient {
  def apply(http: HttpFetch, baseUrl: String, venue: UsChainVenues.WebediaVenue, cinema: Cinema, today: => LocalDate): GatsbyBoxOfficeClient =
    new GatsbyBoxOfficeClient(http, baseUrl, venue.theaterId, cinema,
      timeZone = venue.zoneId, venuePath = Some(venue.venuePath), today = today, market = GatsbyBoxOfficeParser.Market.Us)
}
