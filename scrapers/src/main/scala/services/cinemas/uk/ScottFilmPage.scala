package services.cinemas.uk

import org.jsoup.Jsoup
import services.cinemas.common.FilmDetail

/**
 * Pure parser for a film's page on a Scott Cinemas site (`<town>.scottcinemas.co.uk/film/<slug>`, captured 2026-12-04).
 * The page is the film's showings again under the site's chrome: its synopsis is the listing's own cut text and it names no
 * director, cast, genre or year. What it adds is the trailer, in the `og:video` meta (a YouTube embed URL) a film with a
 * trailer carries. The page answers the same for a film at any of the chain's venues.
 */
object ScottFilmPage {

  def parse(html: String): FilmDetail =
    FilmDetail(trailerUrl = Option(Jsoup.parse(html).selectFirst("meta[property=og:video]")).map(_.attr("content").trim).filter(_.nonEmpty))
}
