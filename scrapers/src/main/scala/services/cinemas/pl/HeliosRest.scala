package services.cinemas.pl

import java.time.format.DateTimeFormatter
import java.time.{LocalDateTime, ZonedDateTime}

import play.api.libs.json.Reads
import services.cinemas.common.{ScraperParse, SiteFilmId, SiteScreenId}
import tools.{JsonText, TimeValue}

/** Helios's REST API (restapi.helios.pl) as data: what one venue's `/screening`, `/event`, `/movie/{id}` and
 *  `/screen/{id}` bodies read into. [[HeliosRestFeed]] fetches them; [[HeliosClient]] reconciles them with the NUXT
 *  repertoire page. */
object HeliosRest {

  /** One REST screening; `event` when `/event` listed it, `movieId` then the one film the event names, if it names one. */
  final case class ApiScreening(
    id:       String,
    movieId:  Option[SiteFilmId],
    screenId: SiteScreenId,
    release:  String,
    dateTime: Option[LocalDateTime],
    event:    Boolean = false
  ) {
    /** The 2D/NAP/ATMOS… tokens of `release`. */
    def format: List[String] = release.split("/").toList.filter(_.nonEmpty)
  }

  final case class ApiMovieInfo(
    title:         Option[String],
    originalTitle: Option[String],
    duration:      Option[Int],
    description:   Option[String],
    cast:          Seq[String],
    director:      Seq[String],
    year:          Option[Int],
    posterUrl:     Option[String],
    slug:          Option[String],
    countries:     Seq[String],
    genres:        Seq[String],
    trailerUrl:    Option[String],
    ageRating:     Option[String]
  )

  /** One venue's REST read: every screening by its UUID (NUXT's screening `sourceId`), each film body by its id, each
   *  screen's name by its id. */
  final case class RestData(
    screeningsById: Map[String, ApiScreening],
    movieDetails:   Map[SiteFilmId, ApiMovieInfo],
    screenNames:    Map[SiteScreenId, String]
  )

  private val OffsetDtf = DateTimeFormatter.ISO_OFFSET_DATE_TIME

  def parseApiScreenings(body: String): Map[String, ApiScreening] =
    decoded(body)(using HeliosRestWire.screeningsReads).getOrElse(Nil).flatMap { s =>
      for {
        id       <- s.id
        movieId  <- s.movieId
        screenId <- s.screenId
      } yield id -> ApiScreening(id, Some(movieId), screenId, s.release.getOrElse(""), warsawTime(s.timeFrom))
    }.toMap

  // The `/event` endpoint returns one entry per event screening (a flat array),
  // each with its `screeningId`, `screenId` and `release`. We map them
  // into the same ApiScreening shape used for room/format enrichment. Each entry also
  // names the film(s) it screens (`items[].movieId`): an event of ONE film takes that
  // film's REST body — the director, cast and year the repertoire page never states for
  // an event; a pack of several (a marathon) names none of them, no `movieId`.
  def parseEventScreenings(body: String): Map[String, ApiScreening] =
    decoded(body)(using HeliosRestWire.eventsReads).getOrElse(Nil).flatMap { e =>
      for {
        id       <- e.screeningId
        screenId <- e.screenId
      } yield {
        val films = e.items.getOrElse(Nil).flatMap(_.movieId).distinct
        id.value -> ApiScreening(id.value, movieId = films match { case Seq(only) => Some(only); case _ => None }, screenId,
          e.release.getOrElse(""), warsawTime(e.timeFrom), event = true)
      }
    }.toMap

  def parseApiMovieBody(body: String): Option[ApiMovieInfo] =
    decoded[HeliosRestWire.Movie](body).flatMap(movie =>
      movie.title.filter(_.nonEmpty).map { title =>
        ApiMovieInfo(
          title         = Some(title),
          originalTitle = movie.originalTitle.filter(_.nonEmpty),
          duration      = movie.duration,
          description   = movie.description.filter(_.nonEmpty).map(tools.TextNormalization.stripHtml),
          cast          = commaList(movie.filmCast),
          director      = commaList(movie.director),
          year          = movie.yearOfProduction.flatMap(s => s.take(4).toIntOption),
          posterUrl     = movie.poster.filter(_.startsWith("http")),
          slug          = movie.slug.filter(_.nonEmpty),
          countries     = commaList(movie.country),
          genres        = movie.genres.map(tools.TextNormalization.titleCaseIfAllLower),
          trailerUrl    = trailerUrl(movie.trailer),
          ageRating     = movie.rating.flatMap(parseAgeRating)
        )
      })

  /** A `/screen/{id}` body's room name. */
  def parseScreenName(body: String): Option[String] =
    decoded[HeliosRestWire.Screen](body).flatMap(_.name)

  /** The body decoded as an `A`; nothing for a body that is no JSON or does not decode (an error page, a non-array feed). */
  private def decoded[A](body: String)(using Reads[A]): Option[A] =
    JsonText.parsed(body).flatMap(_.asOpt[A])

  private def warsawTime(timestamp: Option[String]): Option[LocalDateTime] =
    timestamp.flatMap(stamp =>
      TimeValue.of(ZonedDateTime.parse(stamp, OffsetDtf).withZoneSameInstant(models.TimeZones.Poland).toLocalDateTime))

  private def commaList(text: Option[String]): Seq[String] = text.toSeq.flatMap(ScraperParse.commaItems)

  // Helios ships `genres: [{id, name, description}]` with lowercase Polish names ("science fiction", "dramat"); they are
  // title-cased in `parseApiMovieBody` so the display layer doesn't have to special-case this source's casing.

  // Helios ships `trailers: [<youtube embed URL>]`. Take the first
  // entry; for non-embed YouTube URLs (live API has been seen to mix
  // both shapes) we re-canonicalise to the watch URL and let the
  // view layer convert back to /embed/ via TrailerEmbed.
  private def trailerUrl(first: Option[String]): Option[String] =
    first.filter(_.nonEmpty)
      .flatMap(u => models.TrailerEmbed.youTubeId(u).map(id => s"https://www.youtube.com/watch?v=$id"))

  // Helios ships `ratings: [{cinemaGroupId, symbol, value, description}]` — the
  // Polish age certificate. `symbol`/`value` are the clean short form ("15",
  // "7", "0"); `description` is the verbose "od lat 15" / "b.o.". Take the FIRST
  // rating's `symbol` (falling back to `value`) as the clean numeric label. The
  // "no restriction" marker — symbol "0" or description "b.o." (bez ograniczeń) —
  // is filtered to `None` here before `AgeRating.normalize`, which only strips
  // blanks/placeholders and can't know Helios's local convention. Empty
  // `ratings` → `None`.
  private def parseAgeRating(rating: HeliosRestWire.Rating): Option[String] = {
    val symbol        = rating.symbol.filter(_.nonEmpty).orElse(rating.value.filter(_.nonEmpty))
    val description   = rating.description.map(_.trim)
    val noRestriction = symbol.contains("0") || description.exists(_.equalsIgnoreCase("b.o."))
    if (noRestriction) None else symbol.flatMap(services.cinemas.common.AgeRating.normalize)
  }
}
