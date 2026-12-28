package services.enrichment

import tools.Spaces.trimmed
import models.{ImdbId, TmdbId}
import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import tools.{HttpFetch, HttpRead, ReadOutcome}

/**
 * A film's external ids, read off its Letterboxd page. Every Letterboxd film
 * page carries BOTH ids we care about:
 *   - the TMDB id on the `<body data-tmdb-id="…" data-tmdb-type="movie">` tag, and
 *   - the IMDb id in the footer link `<a href="…imdb.com/title/tt…">`.
 *
 * Asked only for a slug a venue's own page links. Its id redirects (`/tmdb/{id}/`, `/imdb/{id}/`) are not asked: they
 * answer a bot challenge since 2026-12-14, and Letterboxd's ids are TMDB's own, so they filled no id TMDB left blank.
 * An ID source, NOT a rating source: Letterboxd's own rating is deliberately ignored.
 */
class LetterboxdClient(http: HttpFetch) {
  import LetterboxdClient.*

  /** Read the film page of a Letterboxd slug (`/film/<slug>/`, which its robots.txt allows) — the catalogue mapping's
   *  fallback for a slug a venue page links that Wikidata states on no item. `None` when Letterboxd knows no film by
   *  that slug (a 404). A read that failed, or a page that is no film's (a challenge), throws: it was
   *  `Try(...).toOption`, which read a Cloudflare block as "no such film". */
  def bySlug(slug: String): Option[FilmIds] = {
    val url = s"$Site/film/${slug.trim}/"
    HttpRead.text(http, url)(page => answer(url, page)).toOptionOrThrow
  }

  private def answer(url: String, page: String): ReadOutcome[FilmIds] =
    if FilmPageMarkers.exists(page.contains) then ReadOutcome.Answered(parse(page))
    else ReadOutcome.unexpectedBody(url, "not a film page", page)

  /** Pure parse of a Letterboxd film page. Returns whichever ids are present.
   *  A `data-tmdb-type` other than "movie" (Letterboxd also catalogues TV)
   *  suppresses the tmdbId so we never hand a TV id to the movie pipeline. */
  def parse(html: String): FilmIds = {
    val body = Jsoup.parse(html).body()
    val tmdbId =
      if body.attr("data-tmdb-type") == "movie" then
        body.attr("data-tmdb-id").trimmed.toIntOption.map(TmdbId(_))
      else None
    val imdbId = body.select("a[href*=/title/tt]").asScala.iterator
      .flatMap(a => ImdbIdPattern.findFirstIn(a.attr("href")).map(ImdbId(_)))
      .nextOption()
    FilmIds(tmdbId, imdbId)
  }
}

object LetterboxdClient {
  private val Site         = "https://letterboxd.com"
  private val ImdbIdPattern = """tt\d+""".r
  /** Every film (or TV) page's `<body>` carries these. */
  private val FilmPageMarkers = Seq("data-tmdb-type=", "data-type=\"film\"")

  /** The two external ids Letterboxd publishes on a film page. */
  case class FilmIds(tmdbId: Option[TmdbId], imdbId: Option[ImdbId])
}
