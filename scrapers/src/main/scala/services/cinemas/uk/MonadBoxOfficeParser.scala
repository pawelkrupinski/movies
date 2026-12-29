package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.Json
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.MonadWire.*
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of a venue's box office on Monad's ticketing software (Mareel, Lerwick: `tickets.shetlandarts.org/sales`; Haslemere
 * Hall: `www.haslemerehall.co.uk/sales`; captured 2026-12-07). The site is a Vue app, but the server hands it its data:
 *
 *  - the film category page embeds its folder (`var _Folder = {…};`), whose id the box office's own list call
 *    (`Ajax.svc/FolderGetChildrenPaged`, a JSON POST the page itself makes) asks for the films under; each result is a film's
 *    folder with its path under the category's (`/Categories/film/<film>`; Mareel's list also holds its quiz, Minis and workshops, which are no film);
 *  - a film's page embeds its folder (title, `FolderDescription`, `ImageId` the poster, `ExtraData.BBFCRating`, `WebCopy.MAIN` the
 *    full text with the YouTube trailer's iframe) and `var _FolderChildren = […];`, one folder a SCREENING: `FolderPerformanceDate`
 *    ("Wed 9 Dec 2026") and `FolderPerformanceTime` ("3:00 pm") as the venue prints them, the screen in `FolderSpaceData` and the
 *    screening's own page in `FolderPerformanceUrl`. A film with ONE screening has no children: the folder's own `ExtraData` carries
 *    that screening's date and time. A venue may print the certificate after the title ("GHOSTS (PG)"): it is the age rating and
 *    leaves the title.
 *
 * The page's "running time" is the slot with the adverts and trailers, so no running time is read. It offers no cast, director, year,
 * country or genre.
 */
object MonadBoxOfficeParser {

  /** The id of the Film category's folder, from its page. */
  def filmFolderId(categoryHtml: String): MonadFolderId =
    decoded[Folder](categoryHtml, "_Folder").flatMap(_.folderId).getOrElse(throw new IllegalArgumentException("the Film category page embeds no folder id — the box office changed"))

  /** The body of the list call that asks for the films under a folder. */
  def listRequest(folderId: MonadFolderId): String =
    s"""{"folderId":"$folderId","folderAndProductFilter":null,"page":1,"pageSize":100}"""

  /** The paths of the film pages named by a list answer, under the film `category`'s own path; every folder the list counts must be in it, or the list was paged. */
  def filmPaths(category: String, listJson: String): Seq[String] = {
    val filmPath = category.stripPrefix("/sales").toLowerCase(java.util.Locale.ROOT) + "/"
    val answer  = Json.parse(listJson.stripPrefix("﻿")).asOpt[ListAnswer].flatMap(_.list)
    val folders = answer.flatMap(_.results).getOrElse(throw new IllegalArgumentException("no 'Results' in the Film folder's list — the box office changed"))
    val count   = answer.flatMap(_.count)
    require(count.contains(folders.size), s"the Film folder lists $count folders and answered ${folders.size}: page it")
    folders.flatMap(_.extra.browseUrl).filter(_.toLowerCase(java.util.Locale.ROOT).contains(filmPath))
  }

  /** The film a page describes with its screenings within the horizon of `today`; none when none is on sale. */
  def film(html: String, url: String, origin: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val folder = Json.parse(embedded(html, "_Folder")).as[Folder]
    val showtimes = screenings(html, folder).flatMap(screening(_, origin, today))
      .filter(at => ScrapeHorizon.includes(today)(at.dateTime.toLocalDate)).sortBy(_.dateTime)
    val (printedTitle, titleCertificate) = folder.safeName.getOrElse(throw new IllegalArgumentException("the folder has no FolderSafeName — the box office changed")).plain match {
      case CertifiedTitle(title, certificate) => (title.nn, AgeRating.normalize(certificate.nn)) // `.nn`: the pattern's groups bound here are mandatory
      case title                              => (title, None)
    }
    val main = Jsoup.parseBodyFragment(folder.webCopyMain.getOrElse(""))
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie      = UkText.movieTitled(printedTitle),
      cinema     = cinema,
      posterUrl  = folder.imageId.filterNot(_.value.matches("""[0\-]+""")).map(id => s"$origin/sales/Images/Image.ashx?ImageId=${id.value}"),
      filmUrl    = Some(url),
      synopsis   = folder.description.map(text => Jsoup.parse(text).text.plain).filter(_.nonEmpty)
        .orElse(main.select("p").asScala.map(_.text.plain).find(_.nonEmpty)),
      showtimes  = showtimes,
      trailerUrl = main.select("iframe[src]").asScala.map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer(_)).headOption,
      ageRating  = folder.extra.bbfcRating.flatMap(AgeRating.normalize).orElse(titleCertificate)))
  }

  /** The screenings a film page lists: its children, or the folder itself when it has the one. */
  private def screenings(html: String, folder: Folder): Seq[Folder] =
    decoded[Seq[Folder]](html, "_FolderChildren").getOrElse(Seq(folder))

  private val CertifiedTitle = """^(.*\S)\s*\((U|PG|12A?|15|18|R18)\)$""".r

  private def screening(performance: Folder, origin: String, today: LocalDate): Option[Showtime] = {
    val extra = performance.extra
    for
      day  <- extra.performanceDate
      time <- extra.performanceTime
      at   <- UkPrintedDay.spokenSlot(s"$day $time", today)
    yield Showtime(at, extra.performanceUrl.map(origin + _), extra.spaceData.map(_.plain).filter(_.nonEmpty), Nil)
  }

  /** The JSON a page assigns to a variable of its own (`var _Folder = {…};`), one line each. */
  private def embedded(html: String, name: String): String =
    s"""var $name = (.+);""".r.findFirstMatchIn(html).map(_.group(1).nn) // `.nn`: the group is mandatory
      .getOrElse(throw new IllegalArgumentException(s"the page embeds no $name — the box office changed"))

  /** The page's embedded variable as an `A`, none when it is none. */
  private def decoded[A: play.api.libs.json.Reads](html: String, name: String): Option[A] = Json.parse(embedded(html, name)).asOpt[A]
}
