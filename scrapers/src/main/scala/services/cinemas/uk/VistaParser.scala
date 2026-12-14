package services.cinemas.uk

import java.time.{LocalDate, OffsetDateTime}
import java.util.Locale


import models.*
import play.api.libs.json.Json
import services.cinemas.uk.VistaWire.given
import services.cinemas.common.{AgeRating, SiteFilmId, SiteScreenId, SiteScreeningId}
import tools.TimeValue

/**
 * Pure parsers for a Vista chain's `ocapi/v1` JSON (Odeon's `WSVistaWebClient`, Curzon's `digital-api`) — kept out of
 * [[VistaClient]] so a spec can feed recorded payloads straight in (no HTTP, no
 * auth). Three shapes, one per endpoint the client touches:
 *
 *   - `sites`                                   → [[parseSites]]      (roster self-check)
 *   - `film-screening-dates?siteIds=<id>...`       → [[parseScreeningDates]] (the horizon)
 *   - `showtimes/by-business-date/<date>?siteIds=<id>...` → [[parseShowtimes]] (a day's films)
 *
 * Both date and showtimes answers may span several venues (`siteIds` repeated: Curzon asks for its whole estate in
 * one call); each parse keeps the one venue's `siteId` it is asked for, so a venue-only answer and the estate's
 * answer give that venue the same rows.

 * The showtimes payload is self-contained: `showtimes[]` reference films,
 * screens and attributes by id, resolved against the `relatedData` blocks in the
 * same response — so one call yields fully-formed [[CinemaMovie]]s.
 */
class VistaParser(val chain: VistaChain) {

  /** The film's poster on the chain's Vista media CDN ([[VistaChain.posterUrl]]): the ocapi film carries no image field, and the id is in every showtimes payload. */
  def posterUrl(filmId: SiteFilmId): String = chain.posterUrl(filmId)

  def parseSites(json: String): Seq[VistaParser.VistaSite] =
    Json.parse(json).as[VistaWire.Sites].sites.flatMap { s =>
      for {
        id   <- s.id
        name <- s.name
      } yield VistaParser.VistaSite(id, name)
    }

  /** The business dates venue `siteId` has a programme on — the client's horizon. Each `filmScreeningDates[]` entry
   *  is one date, kept when a film screening of it names the venue; deduped + sorted. */
  def parseScreeningDates(json: String, siteId: VistaSiteId): Seq[LocalDate] =
    Json.parse(json).as[VistaWire.ScreeningDates].filmScreeningDates
      .filter(namesSite(_, siteId))
      .flatMap(_.businessDate)
      .flatMap(s => TimeValue.of(LocalDate.parse(s)))
      .distinct.sorted

  private def namesSite(date: VistaWire.ScreeningDate, siteId: VistaSiteId): Boolean =
    date.filmScreenings.exists(_.sites.exists(_.siteId.contains(siteId)))

  /** A day's showtimes at venue `siteId` → one [[CinemaMovie]] per film, showtimes deduped by
   *  (time, booking, room, format) and time-ordered. Films/screens/attributes
   *  are resolved out of `relatedData`. */
  def parseShowtimes(json: String, cinema: Cinema, siteId: VistaSiteId): Seq[CinemaMovie] = {
    val day     = Json.parse(json).as[VistaWire.Showtimes]
    val related = new RelatedData(day)
    day.showtimes.filter(_.siteId.contains(siteId))
      .flatMap(showtimeRow(_, related))
      .groupBy(_.filmId).toSeq.sortBy(_._1)
      .flatMap { case (_, group) => group.headOption.map(cinemaMovie(_, group, related, cinema)) }
  }

  /** One `showtimes[]` entry, kept when it names a known film with a title and a
   *  parseable start. */
  private def showtimeRow(st: VistaWire.Showtime, related: RelatedData): Option[RawShowtime] =
    for {
      filmId   <- st.filmId
      film     <- related.films.get(filmId.value)
      title    <- film.title.map(_.trim).filter(_.nonEmpty)
      startsAt <- st.startsAt
      when     <- TimeValue.of(OffsetDateTime.parse(startsAt).toLocalDateTime)
    } yield {
      // Release year deliberately NOT taken from `film.releaseDate`: it is the chain's own release of the
      // film, a re-release's included, so trusting it would misfile classics. It bounds the film's year
      // instead (`releaseYearUpperBound`); the year is left to EmbeddedYear / TMDB enrichment downstream.
      RawShowtime(
        filmId   = filmId,
        film     = film,
        title    = title,
        filmUrl  = chain.filmUrl(title, filmId, st.siteId.getOrElse(VistaSiteId(""))),
        showtime = Showtime(
          dateTime   = when,
          bookingUrl = st.id.map(id => chain.bookingUrl(SiteScreeningId(id))),
          room       = st.screenId.flatMap(related.screenName),
          format     = showtimeFormat(st, related)
        )
      )
    }

  /** Format/accessibility tags: `requires3dGlasses` plus the recognised
   *  showtime attributes. Pricing/promo attributes (Saver, £5 web) are
   *  intentionally dropped by `formatToken` so they don't leak into the
   *  user-facing pills. */
  private def showtimeFormat(st: VistaWire.Showtime, related: RelatedData): List[String] = {
    val threeD = if (st.requires3dGlasses.getOrElse(false)) List("3D") else Nil
    val attrs  = st.attributeRefs.getOrElse(Nil)
      .flatMap(related.attributeName).flatMap(formatToken)
    (threeD ++ attrs).distinct
  }

  /** One film's rows (`head` the first of `group`) → its [[CinemaMovie]]. */
  private def cinemaMovie(head: RawShowtime, group: Seq[RawShowtime], related: RelatedData, cinema: Cinema): CinemaMovie = {
    val film = head.film
    CinemaMovie(
      movie       = Movie(
        title          = head.title,
        runtimeMinutes = film.runtimeInMinutes.filter(_ > 0),
        genres         = related.filmGenres(film),
        releaseYearUpperBound = film.releaseDate.flatMap(date => TimeValue.of(LocalDate.parse(date.take(10)).getYear))
      ),
      cinema      = cinema,
      posterUrl   = Some(posterUrl(head.filmId)),
      filmUrl     = head.filmUrl,
      synopsis    = filmSynopsis(film),
      cast        = related.peopleWithRole(film, "Actor"),
      director    = related.peopleWithRole(film, "Director"),
      showtimes   = group.map(_.showtime)
        .distinctBy(s => (s.dateTime, s.bookingUrl, s.room, s.format))
        .sortBy(_.dateTime),
      externalIds = Map(chain.externalIdKey -> head.filmId.value),
      trailerUrl  = film.trailerUrl.filter(_.nonEmpty),
      ageRating   = related.filmAgeRating(film)
    )
  }

  // Prefer the full synopsis; fall back to the short one.
  private def filmSynopsis(film: VistaWire.Film): Option[String] =
    film.synopsis.orElse(film.shortSynopsis).map(_.trim).filter(_.nonEmpty)

  /** The showtimes payload's `relatedData` blocks, indexed by id, and the
   *  lookups that resolve a showtime's or film's references against them. */
  private final class RelatedData(day: VistaWire.Showtimes) {
    private def byId[A](entries: Seq[A])(id: A => Option[String]): Map[String, A] =
      entries.flatMap(e => id(e).map(_ -> e)).toMap

    val films: Map[String, VistaWire.Film] = byId(day.films)(_.id.map(_.value))
    private val screens                    = byId(day.screens)(_.id)
    private val attributes                 = byId(day.attributes)(_.id)
    private val castAndCrew                = byId(day.castAndCrew)(_.id.map(_.value))
    private val genres                     = byId(day.genres)(_.id)
    private val censorRatings              = byId(day.censorRatings)(_.id)

    def screenName(id: SiteScreenId): Option[String] =
      screens.get(id.value).flatMap(_.name).filter(_.nonEmpty)

    def attributeName(id: String): Option[String] =
      attributes.get(id).flatMap(_.name)

    // `relatedData.castAndCrew[].name` splits the person across
    // given/middle/family (some parts blank or space-padded); join the
    // non-blank, trimmed parts into one display name.
    private def personName(memberId: VistaPersonId): Option[String] =
      castAndCrew.get(memberId.value).map { p =>
        Seq(p.givenName, p.middleName, p.familyName).flatten.map(_.trim).filter(_.nonEmpty).mkString(" ")
      }.filter(_.nonEmpty)

    // A film's `castAndCrew[]` are `{castAndCrewMemberId, roles[]}` refs;
    // resolve each id against `relatedData.castAndCrew` and keep those whose
    // roles include `role`, preserving the source order.
    def peopleWithRole(film: VistaWire.Film, role: String): Seq[String] =
      film.credits
        .filter(_.roles.getOrElse(Nil).contains(role))
        .flatMap(_.memberId)
        .flatMap(personName)

    // A film's `genreIds[]` resolved against `relatedData.genres[].name.text`.
    def filmGenres(film: VistaWire.Film): Seq[String] =
      film.genreRefs.getOrElse(Nil)
        .flatMap(genres.get)
        .flatMap(_.name).map(_.trim).filter(_.nonEmpty)

    // A film's `censorRatingId` resolved against
    // `relatedData.censorRatings[].classification.text` — the BBFC label
    // ("PG", "U", "15"). AgeRating trims and drops any unclassified placeholder.
    def filmAgeRating(film: VistaWire.Film): Option[String] =
      film.censorRatingRef.flatMap(censorRatings.get)
        .flatMap(_.classification)
        .flatMap(AgeRating.normalize)
  }

  private case class RawShowtime(
    filmId:   SiteFilmId,
    film:     VistaWire.Film,
    title:    String,
    filmUrl:  Option[String],
    showtime: Showtime
  )

  /** [[VistaParser.formatToken]], for a spec or a caller holding the parser. */
  def formatToken(rawName: String): Option[String] = VistaParser.formatToken(rawName)
}

object VistaParser {

  /** One venue in the `sites` roster — id + display name. The roster carries no
   *  public slug, so it's used to self-check which `siteId`s exist (against
   *  `docs/venue-maps/ODEON-VENUE-MAP.tsv`), not to build URLs. */
  case class VistaSite(id: String, name: String)

  /** Map a Vista showtime-attribute display name to a user-facing format /
   *  accessibility token, or `None` for attributes that aren't a screen format
   *  or an access feature (pricing tiers like "Saver"/"£5 web", promos,
   *  content warnings). A curated data table rather than an allow-everything
   *  passthrough: the attribute list mixes format, accessibility, pricing and
   *  promo tags undifferentiated by the API, and only the first two belong on a
   *  showtime pill. Substring-matched so a decorated variant ("IMAX with Laser",
   *  "Dolby Atmos") still resolves. */
  def formatToken(rawName: String): Option[String] = {
    val name = rawName.toLowerCase(Locale.ROOT).trim
    FormatTokens.collectFirst { case (matches, token) if matches(name) => token }
  }

  /** [[formatToken]]'s table, first match wins: what a lower-cased attribute name contains, and its token. */
  private val FormatTokens: Seq[(String => Boolean, String)] = Seq(
    containsAny("imax")                                    -> "IMAX",
    containsAny("screenx")                                 -> "ScreenX",
    containsAny("4dx")                                     -> "4DX",
    containsAny("isense")                                  -> "iSense",
    containsAny("dolby")                                   -> "Dolby",
    containsAny("d-box", "dbox")                           -> "D-BOX",
    containsAny("70mm")                                    -> "70mm",
    containsAny("35mm")                                    -> "35mm",
    containsAny("recliner")                                -> "Recliner",
    containsAny("gallery")                                 -> "The Gallery",
    containsAny("silver")                                  -> "Silver Cinema",
    containsAny("audio described")                         -> "Audio Described",
    ((name: String) => containsAny("open captioned", "subtitled")(name) || name.endsWith("(sub)")) -> "Subtitled",
    containsAny("closed captioned")                        -> "Closed Captions",
    containsAny("relaxed", "autism")                       -> "Relaxed",
    containsAny("kids club", "baby club", "odeon kids")    -> "Kids",
    containsAny("wheelchair")                              -> "Wheelchair Accessible"
  )

  private def containsAny(needles: String*)(name: String): Boolean = needles.exists(name.contains)
}
