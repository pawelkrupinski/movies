package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale


import models.*
import org.jsoup.Jsoup
import play.api.libs.json.{JsObject, Json}
import services.cinemas.common.{ScrapeClock, ScrapeRuntime}
import services.cinemas.common.{ListingFacts, ListingPageScraper, ScraperParse, SlotsToMovies}
import services.titles.FormatTags
import services.titles.rules.TitleRuleKey
import services.titles.TitleNormalizer
import tools.{HttpFetch, TimeValue}

/**
 * Kino Bajka (Lublin) — the art-house cinema run by Centrum Kultury, at
 * ul. Radziszewskiego 8. Its WordPress repertoire page at `/repertuar/` no
 * longer server-renders the schedule as HTML; the whole advance window now
 * ships as an HTML-entity-encoded JSON blob in the `data-dane` attribute of the
 * page's `<div id="rep2">`, which the site's `rep2` widget `JSON.parse`s
 * client-side to build the day blocks. No AJAX round-trip — a single page fetch
 * still carries every screening, so the scraper just reads the attribute
 * (jsoup entity-decodes it) and parses the JSON.
 *
 * The blob is `{ "buy": <booking-base-url>, "dni": { "YYYY-MM-DD": [film, …] } }`
 * where each film carries:
 *   - `t` → title (cleaned via the `kino-bajka` title rules).
 *   - `u` → the film's detail-page URL (`filmUrl`).
 *   - `p` → poster URL.
 *   - `m` → a "genres · format · NNN min" caption; the trailing `NNN min` is the
 *     runtime (country isn't published here — TMDB enriches it downstream).
 *   - `s` → one entry per showtime: `g` (`HH:MM`, paired with the day's date),
 *     `h` (hall code) and `x` (1 for a past screening). Past screenings are kept
 *     — the day carries the year so they resolve to the right `LocalDateTime`.
 * The top-level `buy` is the ticketing host used as every showtime's booking URL.
 *
 * The listing has everything we display; there's no per-film detail page to
 * fetch (TMDB enriches the rest downstream). One `CinemaMovie` per title, with
 * the screenings merged and sorted.
 */
class KinoBajkaClient(http: HttpFetch, override val cinema: Cinema, titles: TitleNormalizer) extends ListingPageScraper(http, KinoBajkaClient.PageUrl, KinoBajkaClient.PageUrl) {

  import KinoBajkaClient._
  protected def parsePage(html: String): Seq[CinemaMovie] =
    parseHtml(html)

  def parseHtml(html: String): Seq[CinemaMovie] = {
    // jsoup decodes the `data-dane` HTML entities, handing back the raw JSON.
    val dane = Option(Jsoup.parse(html).selectFirst("#rep2"))
      .map(_.attr("data-dane")).filter(_.nonEmpty)
      .map(Json.parse)   // the whole programme: a blob that is not JSON throws, it is not an empty one

    val slots = dane.toSeq.flatMap { root =>
      val booking = (root \ "buy").asOpt[String].filter(_.nonEmpty)
      (root \ "dni").asOpt[JsObject].toSeq.flatMap { dni =>
        dni.fields.flatMap { case (dateStr, films) =>
          dayDate(dateStr).toSeq.flatMap { date =>
            films.asOpt[Seq[JsObject]].getOrElse(Seq.empty).flatMap(parseFilm(_, date, booking, titles))
          }
        }
      }
    }

    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.booking, None, s.format), SlotsToMovies.byTimeBookingAndFormat) { (title, group, showtimes) =>
      val head = group.first
      head.facts.onto(CinemaMovie(
        movie     = head.facts.movie(title),
        cinema    = cinema,
        posterUrl = group.flatMap(_.poster).headOption,
        filmUrl   = group.flatMap(_.filmUrl).headOption,
        showtimes = showtimes
      ))
    }
  }
}

object KinoBajkaClient {

  val BaseUrl = "https://kinobajka.pl"
  val PageUrl = s"$BaseUrl/repertuar/"

  // The `m` caption folds "genres · format · NNN min"; the trailing run is runtime.

  private case class RawSlot(
    title:    String,
    dateTime: LocalDateTime,
    booking:  Option[String],
    poster:   Option[String],
    filmUrl:  Option[String],
    format:   List[String],
    facts:    ListingFacts
  )

  private def dayDate(id: String): Option[LocalDate] =
    TimeValue.of(LocalDate.parse(id))  // the `dni` keys are ISO `YYYY-MM-DD`

  /** Parse one film object under a day into its screenings. */
  private def parseFilm(film: JsObject, date: LocalDate, booking: Option[String], titles: TitleNormalizer): Seq[RawSlot] = {
    val title   = (film \ "t").asOpt[String]
                    .map(t => titles.cinemaClean(TitleRuleKey("kino-bajka"), t.trim)).filter(_.nonEmpty)
    val filmUrl = (film \ "u").asOpt[String].filter(_.nonEmpty)
    val poster  = (film \ "p").asOpt[String].filter(_.nonEmpty).map(ResizedPoster.fullSize)
    val caption = (film \ "m").asOpt[String].map(_.split("·").iterator.map(_.trim).toSeq).getOrElse(Seq.empty)
    val format  = caption.lift(1).toSeq.flatMap(_.split("/")).flatMap(word => FormatTags.FormatToken.get(word.trim.toLowerCase(Locale.ROOT))).toList
    val facts   = ListingFacts(
      runtime   = caption.lastOption.flatMap(ScrapeRuntime.runtimeMinutesIn),
      genres    = caption.headOption.filterNot(_.contains(" min")).toSeq.flatMap(g => ScraperParse.genreNames(ScraperParse.commaItems(g))),
      ageRating = (film \ "w").asOpt[String].flatMap(_.toIntOption).filter(_ > 0).map(age => s"$age+"))

    title.toSeq.flatMap { t =>
      (film \ "s").asOpt[Seq[JsObject]].getOrElse(Seq.empty).flatMap { slot =>
        (slot \ "g").asOpt[String].flatMap(ScrapeClock.parseHHmm).map { lt =>
          RawSlot(t, LocalDateTime.of(date, lt), booking, poster, filmUrl, format, facts)
        }
      }
    }
  }
}
