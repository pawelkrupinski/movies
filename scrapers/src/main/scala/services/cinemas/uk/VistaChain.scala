package services.cinemas.uk

import java.util.Locale
import services.cinemas.common.{SiteFilmId, SiteScreeningId}

/**
 * A cinema chain served by a Vista `ocapi/v1` backend: where its API and its bearer-bearing www page are, and how its
 * public booking, film and poster URLs are built from the ids ocapi returns. Odeon and Curzon share the API's shape
 * (`sites`, `film-screening-dates`, `showtimes/by-business-date`) and its token, a ~12h JWT embedded in the chain's www
 * page; they differ only in these addresses, so one [[VistaClient]], [[VistaParser]] and [[VistaAuthHarvester]] serve both.
 *
 * @param name         the chain, as logs and errors say it (and, lower-cased, the key its films' external ids are filed under)
 * @param apiBase      the host the ocapi endpoints hang off (`<apiBase>/ocapi/v1/...`)
 * @param tokenPageUrl any www page of the chain: each carries the estate-wide token as `window.initialData.api.authToken`
 * @param posterCdn    Vista's media CDN for the chain, which serves a film's poster by its ocapi film id
 */
sealed abstract class VistaChain(val name: String, val apiBase: String, val tokenPageUrl: String, val posterCdn: String) {

  /** The key a film's ocapi id is filed under in `CinemaMovie.externalIds`. */
  def externalIdKey: String = name.toLowerCase(Locale.ROOT)

  /** The chain's own page for booking the showtime `showtimeId`. */
  def bookingUrl(showtimeId: SiteScreeningId): String

  /** The chain's page for the film, when its address is derivable from what ocapi carries. */
  def filmUrl(title: String, filmId: SiteFilmId, siteId: VistaSiteId): Option[String]

  /** The film's poster on Vista's own media CDN, by the ocapi film id; the `width` matches the card's 480-px slot. */
  def posterUrl(filmId: SiteFilmId): String = s"$posterCdn/media/entity/get/FilmPosterGraphic/$filmId?width=480"
}

object VistaChain {

  /** Odeon, whose Vista WebClient is Cloudflare-gated on egress IP (production reaches it over the residential proxy). */
  case object Odeon extends VistaChain(
    "Odeon", "https://vwc.odeon.co.uk/WSVistaWebClient", "https://www.odeon.co.uk/cinemas/", "https://vwc.odeon.co.uk/CDN") {
    private val Domain = "https://www.odeon.co.uk"

    def bookingUrl(showtimeId: SiteScreeningId): String = s"$Domain/ticketing/seat-picker/?showtimeId=$showtimeId"

    def filmUrl(title: String, filmId: SiteFilmId, siteId: VistaSiteId): Option[String] =
      Some(s"$Domain/films/${slugify(title)}/$filmId/?siteId=$siteId")

    /** Lower-case, `&`→`and`, non-alphanumerics collapsed to single hyphens — the `slugify(title, {strict:true})`
     *  shape Odeon's own film-page URLs use. */
    private def slugify(title: String): String =
      title.toLowerCase(Locale.ROOT)
        .replace("&", " and ")
        .replaceAll("[^a-z0-9]+", "-")
        .replaceAll("^-+|-+$", "")
  }

  /** Curzon: its www site is Cloudflare-challenged but `digital-api.curzon.com` answers a bearer without a browser. */
  case object Curzon extends VistaChain(
    "Curzon", "https://digital-api.curzon.com", "https://www.curzon.com/venues/soho/", "https://curzn-digital-cdn.app.vista.co") {

    def bookingUrl(showtimeId: SiteScreeningId): String = s"https://www.curzon.com/ticketing/seats/$showtimeId/"

    /** Curzon's film pages are filed under a slug of its own (`/films/film-detail/<slug>/`) that ocapi does not carry. */
    def filmUrl(title: String, filmId: SiteFilmId, siteId: VistaSiteId): Option[String] = None
  }
}
