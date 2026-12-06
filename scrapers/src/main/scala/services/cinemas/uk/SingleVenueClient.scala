package services.cinemas.uk

import java.time.Instant

import models.Cinema
import services.cinemas.common.CinemaScraper
import tools.HttpFetch

/** The client of each venue whose own site is read by a client built for it alone (one name here keeps the scraper catalogue's collaborators down). */
object SingleVenueClient {

  def apply(http: HttpFetch, site: UkFeed.SingleVenueSite, cinema: Cinema, clock: () => Instant): CinemaScraper = site match {
    case UkFeed.TivoliWimborne(origin)       => new TivoliWimborneClient(http, origin, cinema, clock)
    case UkFeed.WhitbyPavilion(origin)       => new WhitbyPavilionClient(http, origin, cinema, clock)
    case UkFeed.UltimatePicturePalace(origin) => new UltimatePicturePalaceClient(http, origin, cinema, clock)
    case UkFeed.NorthamptonFilmhouse(origin) => new NorthamptonFilmhouseClient(http, origin, cinema, clock)
    case UkFeed.Gulbenkian(origin)           => new GulbenkianClient(http, origin, cinema, clock)
  }
}
