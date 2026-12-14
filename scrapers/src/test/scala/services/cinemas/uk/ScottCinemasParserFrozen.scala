package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import play.api.libs.json.{JsValue, Json}
import services.cinemas.common.{AgeRating, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a Scott Cinemas venue's `/nowshowing` page (`<town>.scottcinemas.co.uk`: the chain's own site, one per
 * venue, server-rendered; rebuilt 2026-12-09, captured 2026-12-12). The page has a tab panel for each of the next seven days
 * and a last one, `#days-all` ("All films / Advance booking"): an `article.film-card` for every film on sale with a
 * `div.day-times` of time links for EVERY day it has screenings on, to the end of what the venue has put on sale (months
 * ahead: 2027-08-29 at Exmouth). That panel is the venue's whole programme; the day panels repeat it.
 *
 * A time (`a.time`, or `span.time.is-off` when it cannot be booked) carries its start as `data-ts` (epoch seconds, so its
 * year and the venue's clock are exact), its booking path (`/book-now/<film>/<performance>`), and a `data-tip` JSON with the
 * screen and the performance's features ("Subtitled", "Audio described", "Dolby Atmos Sound": the formats the badges keep;
 * its `runtime` is the whole slot, adverts included, not the film's, which only the film page states, [[ScottFilmPage]]).
 * An `is-off` time whose label says "sold out" is listed without a booking page; any other `is-off` time is left out.
 * A card's `data-film` slug is its film page's (`/film/<slug>`), which the listing leaves for the detail fetch.
 */
object ScottCinemasParserFrozen {

  private val Formats = Map("Subtitled" -> "Subtitled", "Audio described" -> "AD", "Dolby Atmos Sound" -> "ATMOS")

  /** The venue's films with every screening on sale from `today` on, one film once. */
  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val allFilms = Option(Jsoup.parse(html, base).selectFirst("div#days-all"))
      .getOrElse(throw new IllegalArgumentException(s"no 'All films' panel on the Scott Cinemas page $base — the template changed"))
    val cards = allFilms.select("article.film-card").asScala.toSeq.flatMap(card(_, base, cinema, today))
    SlotsToMovies.mergeMovies(cards, _.movie.title)
  }

  private def card(card: Element, base: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] =
    Option(card.selectFirst("h3.film-card-title")).map(_.text.collapsedSpaces).filter(_.nonEmpty).map { title =>
      val description = Option(card.selectFirst(".film-card-text")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      val cut         = description.filter(text => text.endsWith("…") || text.endsWith("..."))   // the site cuts a long synopsis
      CinemaMovie(
        movie     = Movie(title = title),
        cinema    = cinema,
        posterUrl = Option(card.selectFirst("img.film-card-picture[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
        filmUrl   = Option(card.selectFirst("[data-film]")).map(_.attr("data-film").trim).filter(_.nonEmpty).map(slug => s"${base.stripSuffix("/")}/film/$slug"),
        synopsis  = description.filter(_ => cut.isEmpty),
        showtimes = card.select(".film-card-times .time[data-ts]").asScala.toSeq.flatMap(screening).filter(s => ScrapeHorizon.includes(today)(s.dateTime.toLocalDate)),
        ageRating = Option(card.selectFirst("img.cert[alt]")).flatMap(img => AgeRating.normalize(img.attr("alt").stripPrefix("Certificate "))),
        synopsisExcerpt = cut)
    }

  /** A time as its screening: a sold-out one without its booking path, any other time that cannot be booked none. */
  private def screening(time: Element): Option[Showtime] = {
    val soldOut = time.hasClass("is-off") && time.attr("aria-label").contains("sold out")
    Option.when(!time.hasClass("is-off") || soldOut)(time.attr("data-ts")).flatMap(_.toLongOption).map { seconds =>
      val tip = Option(time.attr("data-tip")).filter(_.nonEmpty).flatMap(text => Json.parse(text).asOpt[Map[String, JsValue]]).getOrElse(Map.empty)
      Showtime(
        dateTime   = LocalDateTime.ofInstant(Instant.ofEpochSecond(seconds), TimeZones.UnitedKingdom),
        bookingUrl = Option(time.attr("abs:href")).filter(_.contains("/book-now/")),
        room       = tip.get("screen").flatMap(screen => screen.asOpt[Int].map(_.toString).orElse(screen.asOpt[String])).map("Screen " + _),
        format     = tip.get("features").flatMap(_.asOpt[Seq[Map[String, JsValue]]]).getOrElse(Nil).flatMap(_.get("t").flatMap(_.asOpt[String])).flatMap(Formats.get).toList)
    }
  }
}
