package services.cinemas.uk

import java.time.LocalDate
import java.util.Locale

import models.{Cinema, CinemaMovie}
import services.cinemas.common.{BoxOfficeTheaterId, CinemaScraper, GatsbyBoxOfficeClient, ListingFeed, ListingLedger}
import tools.HttpFetch

/**
 * Cineworld — the UK's second-largest chain (87 sites). Cineworld relaunched
 * its entire website 2026-09-17, retiring the `quickbook` data API this class
 * used to speak (chain code 10108, the same Regal-built API family Cinema City
 * Poland and Regal US still run — the unwired [[services.cinemas.us.RegalClient]]
 * speaks the latter — both unaffected; only Cineworld UK's own deployment moved). The whole
 * `/uk/` path prefix now 404s.
 *
 * The new site turns out to run the IDENTICAL Webedia "box office" Gatsby
 * platform already serving Showcase/Everyman/Landmark — same static-query
 * hash for the chain-wide film catalogue, same
 * `/api/gatsby-source-boxofficeapi/schedule` shape, verified live 2026-09-18
 * (`curl` against both, no cookies, identical response shape). So the listing
 * scrape is a plain [[GatsbyBoxOfficeClient]] this class COMPOSES rather than
 * re-implements — see that class's doc for the two-request shape (chain
 * catalogue + one schedule call spanning the whole horizon). The composition root
 * builds it ([[CineworldClient.listing]]) and hands it in.
 *
 * Why Cineworld still has its own class: the chain's listing feed kind ([[ListingFeed.Chain]]), and the home of
 * [[CineworldClient.listing]] and [[CineworldClient.theaterIdOf]]. The film details (synopsis, cast, director,
 * running time, certificate) come with the listing itself: the scrape's third request is the platform's
 * `movies?ids=` endpoint, one request per 50 films ([[GatsbyBoxOfficeClient]]). There is no per-film page fetch: the
 * film page is client-rendered with none of those fields, and a second `movies?ids=` request per film (the retired
 * "Cineworld Enrichment", the same endpoint and the same fields) only duplicated the listing's, failing on
 * Cloudflare for ~12% of films (2026-12-05).
 *
 * `docs/venue-maps/CINEWORLD-VENUE-MAP.tsv` maps every venue's new slug (its
 * platform id is simply the slug's leading segment, UPPERCASED —
 * `g01hn-cineworld-cinema-barnsley` → `G01HN` — verified across all 87 via the
 * site's own `/cinemas/` roster, which gives both in one response) to its
 * [[Cinema]] case object.
 */
class CineworldClient(
  // The listing scrape, unchanged from how Showcase/Everyman already do it — see class doc. Built by
  // `CineworldClient.listing`.
  listing: CinemaScraper
) extends CinemaScraper {

  def cinema: Cinema = listing.cinema
  def scrapeHosts: Set[String] = listing.scrapeHosts
  override def sourceUrl: Option[String] = listing.sourceUrl

  /** A national chain fed by one central platform, so the Filmweb per-cinema
   *  fallback shouldn't shadow it (see `FallbackEligibility`). */
  override def listingFeed: ListingFeed = ListingFeed.Chain

  def fetch()(using ListingLedger): Seq[CinemaMovie] = listing.fetch()
}

object CineworldClient {

  val BaseUrl = "https://www.cineworld.co.uk"

  /** The venue's listing scrape on the chain's Gatsby box office, from its slug off `/cinemas/` (e.g.
   *  "g01hn-cineworld-cinema-barnsley"). The platform id the schedule/catalogue calls need is derived from the slug
   *  ([[theaterIdOf]]) rather than carried as a second roster column, so the venue map has one column to drift, not two. */
  def listing(http: HttpFetch, slug: String, cinema: Cinema, today: => LocalDate): GatsbyBoxOfficeClient =
    new GatsbyBoxOfficeClient(http, BaseUrl, theaterIdOf(slug), cinema, venuePath = Some(s"/cinemas/$slug/"), today = today)

  /** The platform's own venue id — the slug's leading dash-delimited segment,
   *  uppercased. Verified against all 87 venues in the site's `/cinemas/`
   *  roster 2026-09-18: `relatedEntity.id` matched this derivation on every
   *  one, so there is no case this can silently get wrong for a venue the
   *  roster already agrees with. */
  def theaterIdOf(slug: String): BoxOfficeTheaterId = BoxOfficeTheaterId(slug.takeWhile(_ != '-').toUpperCase(Locale.ROOT))
}
