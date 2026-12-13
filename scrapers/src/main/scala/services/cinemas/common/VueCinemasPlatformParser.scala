package services.cinemas.common

import java.time.LocalDateTime
import java.util.Locale


import models.TrailerEmbed
import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.VueFilmWire.{VueAttribute, VueFilm, VueSession}
import tools.TimeValue

/**
 * Pure JSON → `Seq[CinemaMovie]` for the Vue Cinemas platform films endpoint
 * (`{base}/api/microservice/showings/cinemas/{id}/films`) — shared verbatim by
 * Vue UK (`myvue.com`) and CinemaxX Germany (`cinemaxx.de`), which run the same
 * backend. No I/O: [[VueCinemasPlatformClient]] fetches the body and hands it
 * here, so parsing is unit-testable against a recorded fixture.
 *
 * `baseUrl` is needed only to absolutise the relative `bookingUrl`
 * (`/book-tickets/summary/10032/HO00020282/398489` on Vue,
 * `/buchtickets/zusammenfassung/1107/...` on CinemaxX).
 */
object VueCinemasPlatformParser {

  def parse(json: String, cinema: Cinema, baseUrl: String): Seq[CinemaMovie] = {
    val root = baseUrl.stripSuffix("/")
    VueFilmWire.films(Json.parse(json))
      .flatMap(film => toCinemaMovie(film, cinema, root))
  }

  /** The platform's `trailers: [<url>]` (shared with Multikino's API): the first entry, as a YouTube watch URL; none
   *  when it is not a YouTube URL. `hasTrailer` can stay true after the array empties out, so only the array counts. */
  private[cinemas] def youTubeTrailer(film: JsValue): Option[String] = VueFilmWire.film(film).flatMap(youTubeTrailer)

  private def youTubeTrailer(film: VueFilm): Option[String] =
    film.firstTrailer.flatMap(u => TrailerEmbed.youTubeId(u).map(id => s"https://www.youtube.com/watch?v=$id"))

  /** One film, or `None` for an entry with no title: unshowable, and no reason to fail the venue's other films with it. */
  private[cinemas] def toCinemaMovie(film: VueFilm, cinema: Cinema, root: String): Option[CinemaMovie] =
    film.filmTitle.map { title =>
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = film.runningTime.filter(_ > 0),
          // `releaseDate` is the LOCAL theatrical (re-)release date, not the
          // production year — a 2000 film re-run this summer comes back as
          // 2026-xx-xx. Feeding that to TMDB's year-scoped search excludes the
          // actual film and lets a same-titled modern release win, so leave the
          // year unset and let TMDB rank on title (same call MultikinoParser
          // makes against the same upstream schema).
          releaseYear    = None,
          genres         = film.genres,
          // Non-empty on decorated runs ("Chicken Run (2000)" → "Chicken Run",
          // "La La Land (10th Anniversary)" → "La La Land"), which is exactly the
          // TMDB-search fallback it's there for.
          originalTitle  = film.originalTitle.filter(_.nonEmpty).filter(_ != title)
        ),
        cinema      = cinema,
        posterUrl   = absoluteUrl(film.posterImageSrc, root),
        filmUrl     = absoluteUrl(film.filmUrl, root),
        synopsis    = film.synopsisShort.filter(_.nonEmpty).map(tools.TextNormalization.stripHtml),
        cast        = film.cast,
        director    = film.director,
        showtimes   = film.sessions.flatMap(toShowtime(_, root)),
        // `filmId` is the venue-facing booking id ("HO00020282"); `movieXchangeCode`
        // is the cross-brand MovieXchange uuid, the same key MultikinoParser stores
        // under "mxc" — one film, one key across both platforms.
        externalIds = (film.bookingCode.filter(_.nonEmpty).map("vue" -> _) ++
                       film.movieXchangeCode.filter(_.nonEmpty).map("mxc" -> _)).toMap,
        trailerUrl  = youTubeTrailer(film),
        // `certificate` is `{name, description, src}`; `name` is the BBFC label
        // ("15", "PG", lower-case "12a"). AgeRating drops the "tbc" placeholder
        // upstream carries before a film is classified.
        ageRating   = AgeRating.normalize(film.certificateName)
      )
    }

  private def toShowtime(session: VueSession, root: String): Option[Showtime] =
    session.startTime.flatMap(parseLocalDateTime).map { dateTime =>
      Showtime(
        dateTime   = dateTime,
        // Relative on both brands — absolutised against the brand's base URL.
        bookingUrl = absoluteUrl(session.bookingUrl, root),
        room       = session.screenName.filter(_.nonEmpty),
        format     = formatTokens(session.attributes)
      )
    }

  /** Session `attributes[]` → [[Showtime.format]] tokens.
   *
   *  Each attribute carries an `attributeType` (`Session`, `Session_Special`,
   *  `Language`, `Movie`) plus a stable machine `value`. Only the `Session*`
   *  types describe THIS screening's presentation; `Movie` attributes ("Strobe
   *  Lighting", "Family", "Anime") are properties of the film and would be the
   *  same on every row, so they're dropped.
   *
   *  Matching is on `value`, not the display `name`, because the name is
   *  localised per brand while the value isn't — CinemaxX's "Maxximum 3D" and
   *  Vue's "3D" are both `3d`. [[FormatTokens]] order is fixed here (projection
   *  → picture/sound → language/accessibility) rather than taken from the JSON,
   *  so the same screening always yields the same list.
   *
   *  Language: German venues mark an original-with-subtitles screening either as
   *  the `Session` attribute `om-u` or via a `Language` attribute whose name
   *  says "…Untertiteln" — both map to `OmU`, the token
   *  `services.cinemas.common.WebediaShowtimesClient` already uses for Germany. A
   *  screening in the venue's default language gets no language token (matching
   *  Multikino's and Webedia's behaviour), so UK rows stay untagged. */
  private def formatTokens(attributes: Seq[VueAttribute]): List[String] = {
    val presentation = attributes
      .filter(_.attributeType.exists(_.startsWith(SessionAttributePrefix)))
      .flatMap(_.value).map(_.toLowerCase(Locale.ROOT)).toSet
    val subtitled = presentation.contains(SubtitledValue) || attributes.exists(a =>
      a.attributeType.contains(LanguageAttributeType) &&
        a.name.exists(_.toLowerCase(Locale.ROOT).contains(SubtitleWord)))
    val tokens = FormatTokens.collect { case (value, token) if presentation.contains(value) => token }
    (if (subtitled) (SubtitledToken :: tokens.reverse).reverse else tokens).distinct
  }

  /** Attribute `value` → format token, in the order tokens are emitted. Data,
   *  not a chain of `if`s, so a new premium format is one line. Every entry was
   *  observed live on 2026-07-27 (Vue Islington + CinemaxX Berlin). */
  private val FormatTokens: List[(String, String)] = List(
    "epic"           -> "EPIC",     // Vue's large-format screen brand
    "3d"             -> "3D",       // Vue "3D" / CinemaxX "Maxximum 3D"
    "2d"             -> "2D",       // only CinemaxX spells the default out
    "atmos"          -> "ATMOS",
    "hdr"            -> "HDR",      // "HDR by Barco"
    "laser"          -> "LASER",
    "open-captioned" -> "OC",       // on-screen captions for deaf/HoH customers
    "audio"          -> "AD"        // audio description track
  )

  private val SessionAttributePrefix = "Session"      // covers Session + Session_Special
  private val LanguageAttributeType  = "Language"
  private val SubtitledValue         = "om-u"         // CinemaxX "Original mit Untertiteln"
  private val SubtitleWord           = "untertitel"
  private val SubtitledToken         = "OmU"

  private def absoluteUrl(url: Option[String], root: String): Option[String] =
    url.map(_.trim).filter(_.nonEmpty).map(u => if (u.startsWith("http")) u else root + u)

  private def parseLocalDateTime(raw: String): Option[LocalDateTime] =
    TimeValue.of(LocalDateTime.parse(raw.trim))
}
