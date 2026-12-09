package services.cinemas.uk

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * A venue on Veezi's own sessions pages (`data/uk/roster.json` primary `veeziSessions`, Veezi's origin and the venue's site
 * tokens, comma-separated: Cinemarsh at the Marsh Academy, the Gateway Ross-on-Wye, Zeffirellis Ambleside, whose three sites
 * Zeffirellis Main, Fellinis and Zeffs by the Park share the one venue; [[VeeziSessionsParser]]). One request a site holds its
 * whole programme, every day it sells: a film shown on several sites is one listing, each session carrying its site's name as its
 * room. Nothing is read a day at a time.
 *
 * flicks.co.uk, these venues' only source until now, is retired. A failure throws, the scrape fails and the venue keeps its
 * last listing.
 *
 * Veezi writes its days in the language the request prefers, and the worker's fetch prefers Polish: each page is asked for in
 * British English (`Accept-Language`), the language its parser reads ("Sunday 20, December", 24-hour times).
 */
class VeeziSessionsClient(
  source:     HttpFetch,
  origin:     String,
  siteTokens: String,
  venue:      Cinema,
  clock:      () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  private val tokens = siteTokens.split(",").toSeq.map(_.trim).filter(_.nonEmpty)

  private def sessionsPath(token: String): String = "/sessions/?siteToken=" + URLEncoder.encode(token, StandardCharsets.UTF_8)

  /** The venue's own (first) sessions page: Veezi's origin is every venue's host, so it names none. */
  override def sourceUrl: Option[String] = tokens.headOption.map(token => base + sessionsPath(token))

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    VeeziSessionsClient.merged(tokens.flatMap { token =>
      val html = page(sessionsPath(token), VeeziSessionsClient.InEnglish)
      VeeziSessionsParser.films(html, base, cinema, today, Option.when(tokens.size > 1)(VeeziSessionsParser.siteName(html)).flatten)
    })
}

object VeeziSessionsClient {

  /** The language every sessions page is asked in: the one [[VeeziSessionsParser]] reads. */
  private val InEnglish = Map("Accept-Language" -> "en-GB,en;q=0.9")

  /** One listing a title, the sessions of every site it shows on in time order; the first site's facts, a later site's filling what it lacks. */
  def merged(films: Seq[CinemaMovie]): Seq[CinemaMovie] =
    films.groupBy(_.movie.title).values.toSeq.flatMap { same =>
      same.headOption.map(_.copy(
        posterUrl = same.flatMap(_.posterUrl).headOption,
        synopsis  = same.flatMap(_.synopsis).headOption,
        ageRating = same.flatMap(_.ageRating).headOption,
        showtimes = same.flatMap(_.showtimes).distinct.sortBy(_.dateTime)))
    }.sortBy(_.showtimes.headOption.map(_.dateTime))
}
