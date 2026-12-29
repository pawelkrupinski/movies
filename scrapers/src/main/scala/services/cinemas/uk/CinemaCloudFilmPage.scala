package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import models.CinemaMovie
import services.cinemas.common.{AgeRating, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reader of a film's page on a CinemaCloud cinema site (`/film/<slug>`, captured 2026-12-06): the header's badges (the
 * year, the running time, the BBFC certificate), its genres, trailer and portrait poster, the "Synopsis", and the facts
 * "Duration", "Country", "Director" and "Starring". The page's "Info" text (a venue's note, "a complimentary mince pie with
 * every ticket") is no synopsis, and the "Available Sound Formats" are the venue's, not the film's: neither is carried. A film
 * the venue does not show has a page too, with the badges and no synopsis or people.
 *
 * The badge year is not labelled: a re-release or a late UK opening shows the same kind of year as a production year does
 * (1990 on Home Alone, 2027 on an event night). So it is only [[models.Movie.releaseYearUpperBound]], never `releaseYear`.
 */
object CinemaCloudFilmPage {

  private val Year      = """^((?:19|20)\d\d)$""".r
  private val Runtime   = """(?i)^\d+\s*h(?:r|rs|ours?)?(?:\s*\d+\s*m(?:in|ins|inutes?)?)?$|^\d+\s*m(?:in|ins|inutes?)?$""".r
  private val Certified = """(?i)^BBFC Cert (U|PG|12A?|15|18|R18)$""".r

  /** `film` (read off the listing) with what its page adds: runtime, countries, genres, the year as an upper bound, synopsis,
   *  people, poster and trailer; the listing's certificate stays where it has one. */
  def enrich(film: CinemaMovie, html: String): CinemaMovie = {
    val page   = Jsoup.parse(html, "https://cinemacloud.invalid/")
    val badges = page.select(".movie-badges .badge").asScala.map(_.text.plain).filter(_.nonEmpty).toSeq
    val facts  = factsOf(page)
    film.copy(
      movie      = film.movie.copy(
        runtimeMinutes        = facts.get("Duration").orElse(badges.find(Runtime.matches)).flatMap(_.hoursAndMinutes),
        countries             = ScraperParse.labelledItems(facts, "Country"),
        genres                = ScraperParse.labelledItems(facts, "Genre"),
        releaseYearUpperBound = badges.collectFirst { case Year(text) => text.nn.toInt }), // `.nn`: the bound group is mandatory
      posterUrl  = Option(page.selectFirst(".page-header picture source[media*=max-width]")).map(_.attr("srcset")).filter(_.nonEmpty).orElse(film.posterUrl),
      synopsis   = synopsisOf(page),
      cast       = ScraperParse.labelledItems(facts, "Starring"),
      director   = ScraperParse.labelledItems(facts, "Director"),
      trailerUrl = Option(page.selectFirst("[data-video]")).map(_.attr("data-video")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = film.ageRating.orElse(Option(page.selectFirst(".movie-badges img[alt^='BBFC Cert']")).map(_.attr("alt").plain).collect { case Certified(rating) => rating.nn }.flatMap(AgeRating.normalize))) // `.nn`: the bound group is mandatory
  }

  /** The "Duration:", "Director:" ... facts: each a label paragraph followed by its value's. */
  private def factsOf(page: Document): Map[String, String] =
    page.select("p.fw-semibold.text-secondary").asScala.flatMap(label =>
      Option(label.nextElementSibling).map(value => label.text.plain.stripSuffix(":") -> value.text.plain)).filter(_._2.nonEmpty).toMap

  private def synopsisOf(page: Document): Option[String] =
    page.select("h3").asScala.find(_.text.plain == "Synopsis").flatMap(heading => Option(heading.nextElementSibling)).map(_.wholeText.plain).filter(_.nonEmpty)
}
