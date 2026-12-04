package services.cinemas.uk

import java.net.URI

/**
 * A chain's film page read once for every venue: the sites of a platform print the same page for a film whichever
 * venue's host is asked (checked 2026-12-04: Glitterfish's The Light and Parkway sites, Scott Cinemas' sites, a film the
 * asked venue does not show included), so a venue reads its film's page at one venue's host, through the chain's shared
 * detail cache, and the film's page is fetched once per cache lifetime for the chain, not once a venue.
 */
object SharedFilmPage {

  /** `url` with its host replaced by `host`: the same path and query at the chain's one reading host. */
  def at(host: String)(url: String): String = {
    val uri = new URI(url)
    new URI(uri.getScheme, host, uri.getPath, uri.getQuery, uri.getFragment).toString
  }
}
