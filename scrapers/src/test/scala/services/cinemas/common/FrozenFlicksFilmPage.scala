package services.cinemas.common

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import org.jsoup.nodes.Document
import org.jsoup.parser.Parser
import play.api.libs.json.{JsArray, JsLookupResult, JsObject, JsString}
import services.cinemas.common.ScraperParse.jsonText
import tools.JsonLdNodes

/** The hand-lookup reader [[FlicksFilmPage]] replaced, frozen for the equivalence proof; deleted once it has run. */
object FrozenFlicksFilmPage {
  def parse(html: String, slug: String, today: LocalDate): FilmDetail =
    parseDocument(Parser.htmlParser().parseInput(html, ""), slug, today)

  /** What [[parse]] reads off a parsed page — the whole page or its [[slimmed]] parts alike. */
  def parseDocument(document: Document, slug: String, today: LocalDate): FilmDetail = {
    val movie    = movieBlock(document)
    def text(field: String): Option[String] = movie.flatMap(m => jsonText(m \ field))
    def names(field: String): Seq[String]   = movie.fold(Seq.empty[String])(m => listOf(m \ field)).distinct
    val heroMeta = document.select(".movie-hero-v6__meta > span").asScala.map(_.text.trim).toSeq
    val title    = text("name").orElse(Option(document.selectFirst(".movie-hero-v6__title h1")).map(_.text.trim)).getOrElse("")
    val year     = text("dateCreated").flatMap(YearPattern.findFirstIn).orElse(heroMeta.find(YearPattern.matches))
      .flatMap(_.toIntOption)
    FilmDetail(
      synopsis       = text("description"),
      cast           = names("actor"),
      director       = names("director"),
      runtimeMinutes = heroMeta.flatMap(MinutesPattern.findFirstMatchIn).headOption.map(_.group(1).toInt)
        .orElse(text("duration").flatMap(isoMinutes)).filter(_ > 0),
      releaseYear    = year.flatMap(ReReleaseBilling.filmYear(_, s"$title $slug", today)),
      countries      = text("countryOfOrigin").toSeq.flatMap(ScraperParse.commaItems),
      genres         = names("genre"),
      posterUrl      = heroPoster(document).orElse(ScrapeImages.ogImage(document).filter(_.contains(PosterPath))),
      trailerUrl     = movie.flatMap(m => jsonText(m \ "trailer" \ "url")),
      ageRating      = Option(document.selectFirst(".movie-hero-v6__classification")).map(_.text).flatMap(AgeRating.normalize)
    )
  }

  /** The page's schema.org `Movie` node. A block that is not JSON is skipped: the hero line still stands in. */
  private def movieBlock(document: Document): Option[JsObject] = JsonLdNodes.of(document).ofType("Movie").headOption

  /** A schema.org list field, which may be one string or an array of them. */
  private def listOf(value: JsLookupResult): Seq[String] = value.toOption match {
    case Some(JsArray(items)) => items.toSeq.collect { case JsString(s) => s.trim }.filter(_.nonEmpty)
    case Some(JsString(s))    => Seq(s.trim).filter(_.nonEmpty)
    case _                    => Nil
  }

  private def heroPoster(document: Document): Option[String] =
    Option(document.selectFirst(".movie-hero-v6__poster img")).map(_.attr("src").trim)
      .filter(src => src.nonEmpty && !src.contains(PlaceholderPoster))

  /** "T2H33M" → 153. */
  private def isoMinutes(duration: String): Option[Int] =
    IsoDuration.findFirstMatchIn(duration).map(m => Option(m.group(1)).fold(0)(_.toInt) * 60 + Option(m.group(2)).fold(0)(_.toInt))

  private val YearPattern       = """\d{4}""".r
  private val MinutesPattern    = """^(\d+)\s*mins?$""".r
  private val IsoDuration       = """T(?:(\d+)H)?(?:(\d+)M)?""".r
  private val PosterPath        = "/images/movies/poster"
  private val PlaceholderPoster = FlicksDayPage.PlaceholderPoster
}
