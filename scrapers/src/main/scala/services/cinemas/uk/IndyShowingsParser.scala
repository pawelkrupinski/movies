package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, SlotsToMovies, SiteTmdbId, YoutubeVideoId}
import services.identity.measures.MultiFilmBill
import services.identity.vocabulary.CatalogueSources
import services.titles.RelayBanner
import services.cinemas.uk.IndyWire.{Answer, Film, Showing}
import tools.TimeValue

/**
 * Pure reading of the two answers of an Indy Systems venue's GraphQL API ([[IndyClient]]), captured 2026-12-03 (a film's
 * `tmdbId` since 2026-12-06).
 *
 *  - [[days]]: `datesWithShowing`, the days the venue has a published screening on. Its value is a JSON ARRAY PRINTED AS A
 *    STRING (`"[\"2026-12-03\",…]"`), event cinema months ahead included (Market Pavilion to 2027-12-12).
 *  - [[films]]: one answer holding a `showingsForDate` field for each of those days (an alias a day, `d0`, `d1`, …), each
 *    day's published showings with their film. A showing's `time` is an UTC instant (`2026-12-04T19:00:00Z`): the venue's
 *    wall clock is that instant read in the UK.
 *
 * An answer carrying `errors` / `error` is a failure (the API answers 200 with the error in the body): it throws, so a
 * schema change is no empty programme.
 */
object IndyShowingsParser {

  /** One screening with the film it sits under. */
  private final case class Slot(film: Film, dateTime: LocalDateTime, booking: Option[String], room: Option[String], format: List[String])
      extends BookedScreening {
    override def showtime: Showtime = Showtime(dateTime, booking, room, format)
  }

  /** The fields of the showings query: what a screening and its film say. */
  val ShowingFields: String =
    "id time published screen { name } showingBadges { title } " +
      "movie { id name urlSlug duration rating releaseDate directedBy starring synopsis genre countryOfOrigin posterImage trailerYoutubeId tmdbId }"

  /** The query for the day list. */
  val DaysQuery: String = "{ datesWithShowing { value } }"

  /** The query for every one of `days` at once: one aliased `showingsForDate` field a day. */
  def showingsQuery(days: Seq[LocalDate]): String =
    days.zipWithIndex.map { case (day, index) => s"""d$index: showingsForDate(date: "$day") { data { $ShowingFields } }""" }.mkString("{ ", " ", " }")

  /** The days the venue has a screening on, from its `datesWithShowing` answer. */
  def days(answer: String): Seq[LocalDate] = {
    val value = payload(answer).datesValue
      .getOrElse(throw new IllegalArgumentException("requirement failed: no 'datesWithShowing' in the Indy answer — the API changed"))
    Json.parse(value).as[Seq[String]].map(LocalDate.parse).sorted
  }

  /** The venue's films, each with every published showing of the answer within the horizon of `today`.
   *  `origin` is the venue site's, without a trailing slash: it resolves the film pages and the checkout. */
  def films(answer: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val slots = for {
      day     <- payload(answer).days.getOrElse(throw new IllegalArgumentException("the Indy API answered no day fields")).map(_._2)
      showing <- day.showings
      if showing.published
      start   <- showing.time.map(Instant.parse).map(LocalDateTime.ofInstant(_, TimeZones.UnitedKingdom)).toSeq
      if ScrapeHorizon.includes(today)(start.toLocalDate)
    } yield Slot(showing.film.getOrElse(throw new IllegalArgumentException("a showing holds no movie")), start, checkout(showing, origin), showing.screenName, formatsOf(showing))
    SlotsToMovies.fold(slots, slot => slot.film.key.getOrElse(throw new IllegalArgumentException("a film holds no id")), _.showtime)((_, group, showtimes) => movie(group.first.film, showtimes, origin, cinema))
  }

  private def payload(answer: String): IndyWire.Payload = {
    val body = Json.parse(answer).as[Answer]
    require(!body.failed, s"the Indy API answered with an error: ${answer.take(300)}")
    body.payload.getOrElse(throw new IllegalArgumentException(s"the Indy API answered no data: ${answer.take(300)}"))
  }

  private def checkout(showing: Showing, origin: String): Option[String] = for {
    id   <- showing.key
    slug <- showing.film.flatMap(_.urlSlug)
  } yield s"$origin/checkout/showing/$slug/$id"

  private def movie(film: Film, showtimes: Seq[Showtime], origin: String, cinema: Cinema): CinemaMovie = {
    val title = film.name.getOrElse("")
    CinemaMovie(
      movie = Movie(
        title          = title,
        runtimeMinutes = film.duration.filter(_ > 0),
        // The film's `releaseDate` is the venue's to edit and is a re-release's or an event's date as often as the film's
        // own (Die Hard 2026-12-12 at Jam Jar, 1988-07-15 at four others; Elf 2024-12-21): it bounds the year, never states it.
        releaseYearUpperBound = film.releaseDate.flatMap(date => TimeValue.of(LocalDate.parse(date).getYear)),
        countries      = names(film.countryOfOrigin),
        genres         = names(film.genre)),
      cinema     = cinema,
      posterUrl  = film.posterImage.map(image => s"$ImageHost/$image?fit=crop&w=400&h=600&fm=jpeg&auto=format,compress&cs=origin"),
      filmUrl    = film.urlSlug.map(slug => s"$origin/movie/$slug"),
      synopsis   = film.synopsis.map(html => Jsoup.parse(html).text.trim).filter(_.nonEmpty),
      cast       = names(film.starring),
      director   = names(film.directedBy),
      showtimes  = showtimes,
      trailerUrl = film.trailerYoutubeId.map(id => s"https://www.youtube.com/watch?v=${id.value}"),
      ageRating  = film.rating.flatMap(AgeRating.normalize),
      externalIds = tmdbIdOf(film, title).map(CatalogueSources.Indy -> _).toMap
    )
  }

  /** The listing's `indy` catalogue id: the TMDB film the venue's operator picked for it (`SourceReliability.Indy`). Checked
   *  over every UK Indy venue (2026-12-06): 182 of the 183 films carrying one name the right film, re-releases included
   *  (a venue's `releaseDate` is no check of it). The one wrong is a relay: "The Royal Ballet: The Nutcracker" of the
   *  2025/26 season linked to the 2015 recording (TMDB 427300), a house re-staging a work each season under one title. So
   *  a title billing a relay ([[RelayBanner]]: a ballet, opera or theatre broadcast) keeps no id. Nor does a double bill
   *  ([[MultiFilmBill.billsTwoWholeWorksIn]]): "The Gruffalo + The Gruffalo's Child" carries 28118, The Gruffalo (2009) alone,
   *  while a "+ Live Organ" or "+ Q&A" joins no second film and keeps its id. */
  private def tmdbIdOf(film: Film, title: String): Option[String] =
    film.tmdbId.map(_.value).filter(_.forall(_.isDigit)).filterNot(_ => RelayBanner.billed(title) || MultiFilmBill.billsTwoWholeWorksIn(title))

  private val ImageHost = "https://indy-systems.imgix.net"

  /** A comma-separated credit line as its names. */
  private def names(line: Option[String]): Seq[String] = line.toSeq.flatMap(_.split(",").toSeq.map(_.trim).filter(_.nonEmpty))

  /** A screening's accessibility tags (the venue names the rest of its badges after its own strands: Christmas, Silver
   *  Screen, Reserved Seating …, none a format). */
  private def formatsOf(showing: Showing): List[String] =
    showing.badges.flatMap(_.title).flatMap(AccessibilityBadges.get).toList.distinct

  private val AccessibilityBadges: Map[String, String] =
    Map("Audio Described" -> "Audio Described", "Subtitled" -> "Subtitled", "Captioned" -> "Subtitled")
}
