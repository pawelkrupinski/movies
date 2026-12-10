package services.cinemas.pl

import java.time.Instant


import models.*
import models.TrailerEmbed
import play.api.libs.json.*
import services.cinemas.common.{CinemaScraper, ListingLedger}
import services.cinemas.common.ScraperParse
import services.cinemas.common.ScraperParse.jsonText
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * KinoGram (Warszawa, Fabryka Norblina). The ticketing backend is an Apollo
 * GraphQL API whose `getScreeningList` returns every screening with its film
 * fully described inline — so a single POST yields the whole repertoire, no
 * per-film fetches or HTML parsing.
 */
class KinoGramClient(http: HttpFetch) extends CinemaScraper {

  val cinema: Cinema = KinoGram

  private val ApiUrl  = "https://bilety.kinogram.pl/api/graphql"
  private val BookingBase = "https://bilety.kinogram.pl/screening/"
  private val WarsawZone  = models.TimeZones.Poland

  private val Query =
    """{ getScreeningList(query: {}) { id screeningTimeFrom screen { name } movie { id title originalTitle duration description director country yearOfProduction genres { name } posters trailers } } }"""

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(ApiUrl)
  override def sourceKey: Option[String] = Some(CinemaScraper.urlKey(ApiUrl))

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val body = Json.obj("query" -> Query).toString
    // A failed POST propagates: swallowed into `{}` it read as a venue with no screenings.
    listing(Json.parse(HttpRead.postPage(http, ApiUrl, body, "application/json")))
  }

  /** The screening list's films, one per linked movie that has a showtime. */
  private def listing(json: JsValue): Seq[CinemaMovie] = {
    val screenings = (json \ "data" \ "getScreeningList").asOpt[JsArray].map(_.value.toSeq).getOrElse(Seq.empty)
    screenings.groupBy(s => (s \ "movie" \ "id").asOpt[String].getOrElse("")).toSeq.flatMap { (movieId, group) =>
      Option.when(movieId.nonEmpty)(group).flatMap(movieOf).filter(_.showtimes.nonEmpty)
    }
  }

  private def movieOf(group: Seq[JsValue]): Option[CinemaMovie] = group.headOption.flatMap(movieOf(_, group))

  private def movieOf(first: JsValue, group: Seq[JsValue]): Option[CinemaMovie] = {
    val movie = first \ "movie"
    (movie \ "title").asOpt[String].filter(_.nonEmpty).map { rawTitle =>
      // The GraphQL title carries the screening version ("… (Dolby Atmos)");
      // peel it off and surface any recognised badge token on the showtimes.
      val (title, format) = FormatTags.extractFormatTags(rawTitle)
      CinemaMovie(
        movie     = Movie(
          title          = title,
          runtimeMinutes = (movie \ "duration").asOpt[Int].filter(_ > 0),
          releaseYear    = (movie \ "yearOfProduction").asOpt[String].flatMap(s => s.take(4).toIntOption),
          originalTitle  = (movie \ "originalTitle").asOpt[String].filter(_.nonEmpty),
          countries      = commaList(movie \ "country").map(KinoGramClient.toPolishCountry),
          genres         = ScraperParse.jsonObjectNames(movie \ "genres").map(tools.TextNormalization.titleCaseIfAllLower)
        ),
        cinema    = cinema,
        posterUrl = firstString(movie, "posters").filter(_.nonEmpty),
        // description is bilingual: "[PL] …polski… [/PL] [EN] …english… [/EN]".
        // Keep only the Polish part.
        synopsis  = (movie \ "description").asOpt[String]
                      .map(_.replaceFirst("^\\[PL\\]\\s*", "").split("\\[/PL\\]").headOption.getOrElse("").trim)
                      .filter(_.nonEmpty).map(tools.TextNormalization.stripHtml),
        director  = commaList(movie \ "director"),
        showtimes = showtimesOf(group, format),
        externalIds = Map.empty,
        trailerUrl = firstString(movie, "trailers")
                      .filter(_.nonEmpty).flatMap(u => TrailerEmbed.youTubeId(u).map(id => s"https://www.youtube.com/watch?v=$id"))
      )
    }
  }

  private def commaList(field: JsLookupResult): Seq[String] = jsonText(field).toSeq.flatMap(ScraperParse.commaItems)

  private def firstString(movie: JsLookupResult, field: String): Option[String] =
    (movie \ field).asOpt[JsArray].flatMap(_.value.headOption).flatMap(_.asOpt[String])

  private def showtimesOf(group: Seq[JsValue], format: List[String]): Seq[Showtime] =
    group.flatMap { s =>
      (s \ "screeningTimeFrom").asOpt[String].flatMap(timestamp => TimeValue.of(Instant.parse(timestamp))).map { inst =>
        val id = (s \ "id").asOpt[String]
        Showtime(inst.atZone(WarsawZone).toLocalDateTime, id.map(BookingBase + _),
          (s \ "screen" \ "name").asOpt[String].filter(_.nonEmpty), format)
      }
    }.distinctBy(_.dateTime).sortBy(_.dateTime)
}

object KinoGramClient {

  /** The GraphQL `country` field uses English names while every other source
   *  (and the UI) uses Polish; map the common ones so countries merge. Unknown
   *  names pass through unchanged. */
  private val CountryPl: Map[String, String] = Map(
    "The United States of America" -> "USA", "United States of America" -> "USA", "United States" -> "USA", "USA" -> "USA",
    "UK" -> "Wielka Brytania", "United Kingdom" -> "Wielka Brytania", "Great Britain" -> "Wielka Brytania",
    "France" -> "Francja", "Germany" -> "Niemcy", "Poland" -> "Polska", "Italy" -> "Włochy", "Spain" -> "Hiszpania",
    "Canada" -> "Kanada", "Australia" -> "Australia", "Japan" -> "Japonia", "Ireland" -> "Irlandia",
    "Belgium" -> "Belgia", "Netherlands" -> "Holandia", "Sweden" -> "Szwecja", "Denmark" -> "Dania",
    "Norway" -> "Norwegia", "Switzerland" -> "Szwajcaria", "Austria" -> "Austria", "Czech Republic" -> "Czechy",
    "Czechia" -> "Czechy", "Ukraine" -> "Ukraina", "Russia" -> "Rosja", "China" -> "Chiny", "South Korea" -> "Korea Południowa"
  )

  def toPolishCountry(s: String): String = CountryPl.getOrElse(s, s)
}
