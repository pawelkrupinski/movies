package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, FilmDetail, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure parser for a film's page on a CinemaCloud cinema site (`/film/<slug>`, captured 2026-12-06): the header's badges (the
 * year, the running time, the BBFC certificate, and a label for an event recording such as "National Theatre Live"), its
 * genres, trailer and portrait poster, the "Synopsis", and the facts "Duration", "Country", "Director" and "Starring". The page's
 * "Info" text (a venue's note, "a complimentary mince pie with every ticket") is no synopsis, and the "Available Sound
 * Formats" are the venue's, not the film's: neither is carried. A film the venue does not show has a page too, with the badges and
 * no synopsis or people.
 *
 * The badge year is the film's own only for a film released before `today`'s year and no event recording: a year of the
 * current or a later one is a film's opening (or an event's night), which is never `releaseYear` (a detail has no upper-bound
 * field to carry it into), and an event recording's year is the broadcast's.
 */
object CinemaCloudFilmPage {

  private val Year      = """^((?:19|20)\d\d)$""".r
  private val Runtime   = """(?i)^\d+\s*h(?:r|rs|ours?)?(?:\s*\d+\s*m(?:in|ins|inutes?)?)?$|^\d+\s*m(?:in|ins|inutes?)?$""".r
  private val Certified = """(?i)^BBFC Cert (U|PG|12A?|15|18|R18)$""".r

  def parse(html: String, today: LocalDate): FilmDetail = {
    val page   = Jsoup.parse(html, "https://cinemacloud.invalid/")
    val badges = page.select(".movie-badges .badge").asScala.map(_.text.plain).filter(_.nonEmpty).toSeq
    val facts  = factsOf(page)
    val year   = badges.collectFirst { case Year(text) => text.toInt }
    val events = badges.filterNot(badge => Year.matches(badge) || Runtime.matches(badge) || badge.equalsIgnoreCase("TBC") || badge.equalsIgnoreCase("Q&A"))
    FilmDetail(
      synopsis       = synopsisOf(page),
      cast           = facts.get("Starring").toSeq.flatMap(ScraperParse.commaItems),
      director       = facts.get("Director").toSeq.flatMap(ScraperParse.commaItems),
      runtimeMinutes = facts.get("Duration").orElse(badges.find(Runtime.matches)).flatMap(_.hoursAndMinutes),
      releaseYear    = year.filter(_ < today.getYear).filter(_ => events.isEmpty),
      countries      = facts.get("Country").toSeq.flatMap(ScraperParse.commaItems),
      genres         = facts.get("Genre").toSeq.flatMap(ScraperParse.commaItems),
      posterUrl      = Option(page.selectFirst(".page-header picture source[media*=max-width]")).map(_.attr("srcset")).filter(_.nonEmpty),
      trailerUrl     = Option(page.selectFirst("[data-video]")).map(_.attr("data-video")).flatMap(ScraperParse.canonicalTrailer),
      ageRating      = Option(page.selectFirst(".movie-badges img[alt^='BBFC Cert']")).map(_.attr("alt").plain).collect { case Certified(rating) => rating }.flatMap(AgeRating.normalize))
  }

  /** The "Duration:", "Director:" ... facts: each a label paragraph followed by its value's. */
  private def factsOf(page: Document): Map[String, String] =
    page.select("p.fw-semibold.text-secondary").asScala.flatMap(label =>
      Option(label.nextElementSibling).map(value => label.text.plain.stripSuffix(":") -> value.text.plain)).filter(_._2.nonEmpty).toMap

  private def synopsisOf(page: Document): Option[String] =
    page.select("h3").asScala.find(_.text.plain == "Synopsis").flatMap(heading => Option(heading.nextElementSibling)).map(text).filter(_.nonEmpty)

  private def text(block: Element): String = block.wholeText.plain
}
