package services.cinemas.common

import java.time.{Instant, LocalDate, LocalDateTime, ZoneId}


import models.*
import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.titles.FormatTags
import services.titles.NonMovieEventClassifier
import tools.{HttpFetch, HttpRead, TimeValue, WireReads}

/**
 * One German venue's programme from Cineamo — the showtime platform ~1,300 German
 * cinemas publish through, read off its public JSON API (no auth):
 *
 *   GET https://api.cineamo.com/showings?cinemaId=<id>&page=<n>
 *     → { _page_count, _embedded: { showings: [showing…] } }   — 10 a page, by start time
 *
 * Every page is read, never a fixed window: Cineamo carries presales months ahead,
 * where Filmstarts stops at the end of the programme week. Page 1 says how many
 * pages there are; the rest are read side by side ([[ListingPages.readMore]]), and a
 * lost one leaves the listing incomplete rather than failing it.
 *
 * A showing's `name` is the VENUE's title for it, in German ("Shaun das Schaf - Spuk
 * im Kürbisfeld"); its embedded `content.name` is Cineamo's film record, in English
 * ("Shaun the Sheep: The Beast of Mossy Bottom") — carried as the original title, a
 * search hint, never shown. `cineamoMovieId` names that record ("567m"), kept as the
 * listing's `cineamo` catalogue id: a feed's claim of which film the slot is
 * (`SourceReliability.Cineamo`). The record's description is English and is left
 * out, so the German synopsis enrichment finds no venue text to defer to.
 *
 * Start times are UTC instants; they are listed in German wall-clock time.
 */
class CineamoClient(
  http: HttpFetch,
  cinemaId: CineamoClient.CinemaId,
  override val cinema: Cinema,
  /** The day the horizon is measured from, asked per scrape — today in Germany. */
  today: => LocalDate
) extends CinemaScraper {
  import CineamoClient._

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(ApiUrl)

  /** Cineamo publishes no public venue page; the listing is the API's own. */
  override def sourceKey: Option[String] = Some(s"api.cineamo.com/cinema/${cinemaId.value}")

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val referenceDay = today
    val showings = ListingPages.readNumbered("cineamo-pages", pageUrl(cinemaId, _), (_: Page).pageCount, (_: Page).showings)(
      url => parsePage(HttpRead.page(http, url)))
    toMovies(showings.filterNot(_.dateTime.toLocalDate.isBefore(referenceDay)), cinema, referenceDay)
  }
}

object CineamoClient {
  val ApiUrl: String = "https://api.cineamo.com"
  val Zone:   ZoneId = TimeZones.Germany

  /** A venue's id in Cineamo's API. */
  final case class CinemaId(value: String)

  def pageUrl(cinemaId: CinemaId, page: Int): String = s"$ApiUrl/showings?cinemaId=${cinemaId.value}&page=$page"

  final case class Page(showings: Seq[Showing], pageCount: Int)

  final case class Showing(
    title:          String,
    originalTitle:  Option[String],
    catalogueId:    Option[SiteFilmId],
    runtimeMinutes: Option[Int],
    /** The film's GERMAN premiere (`premiereDate`), not its year: Rope (1948) premiered in Germany in 1963. */
    premiere:       Option[LocalDate],
    trailerUrl:     Option[String],
    /** The venue's own poster for an event it made content for (`posterImageUrl`); a catalogue film carries none. */
    posterUrl:      Option[String],
    /** The FSK age (`ageRating`, "18") of an event the venue made content for, as "FSK 18". */
    ageRating:      Option[String],
    dateTime:       LocalDateTime,
    bookingUrl:     Option[String],
    format:         List[String]
  )

  // The wire shapes of `/showings`, lenient as [[WireReads]] says: a missing or oddly typed field is none.
  private[common] final case class WirePage(pageCount: Option[Int], showings: Seq[WireShowing])
  private[common] final case class WireShowing(
    name: Option[String], state: Option[String], startDatetime: Option[String], movieKey: Option[String],
    onlineTicketUrl: Option[String], subtitledLanguage: Option[String], originalLanguage: Option[String],
    /** The names of the showing's boolean flags (`isImax`, `isSubtitled`, …) that are true. */
    flags: Set[String], content: Option[WireContent])
  private[common] final case class WireContent(
    name: Option[String], duration: Option[Int], premiereDate: Option[String], trailerUrl: Option[String],
    posterImageUrl: Option[String], ageRating: Option[String])

  private[common] given Reads[WireContent] = (WireReads.trimmedText("name") and WireReads.lenient[Int]("duration") and
    WireReads.trimmedText("premiereDate") and WireReads.trimmedText("trailerUrl") and WireReads.trimmedText("posterImageUrl") and
    WireReads.trimmedText("ageRating"))(WireContent.apply)
  private val Flags: Reads[Set[String]] = Reads(js => JsSuccess(
    js.asOpt[JsObject].fold(Set.empty[String])(_.fields.collect { case (name, JsBoolean(true)) => name }.toSet)))
  private[common] given Reads[WireShowing] = (WireReads.trimmedText("name") and WireReads.lenient[String]("state") and
    WireReads.lenient[String]("startDatetime") and WireReads.trimmedText("cineamoMovieId") and WireReads.trimmedText("onlineTicketUrl") and
    WireReads.trimmedText("subtitledLanguage") and WireReads.trimmedText("originalLanguage") and Flags and
    (JsPath \ "_embedded" \ "content").readNullable[JsValue].map(_.flatMap(_.asOpt[WireContent])))(WireShowing.apply)
  private[common] given Reads[WirePage] = (WireReads.lenient[Int]("_page_count") and
    (JsPath \ "_embedded" \ "showings").readNullable[JsValue].map(_.flatMap(_.asOpt[JsArray]).fold(Seq.empty[WireShowing])(_.value.toSeq.flatMap(_.asOpt[WireShowing]))))(WirePage.apply)

  /** One `/showings` page. A body without the paging envelope throws — a changed API or
   *  an error page is not a venue with nothing on. */
  def parsePage(body: String): Page = {
    val wire = Json.parse(body).as[WirePage]
    val pageCount = wire.pageCount.getOrElse(throw new IllegalStateException(s"Cineamo answered no _page_count: ${body.take(300)}"))
    Page(wire.showings.flatMap(toShowing), pageCount)
  }

  private[common] def toShowing(wire: WireShowing): Option[Showing] =
    for {
      billed   <- wire.name
      if wire.state.forall(_ == "scheduled")
      instant  <- wire.startDatetime.flatMap(s => TimeValue.of(Instant.parse(s)))
    } yield {
      val content = wire.content.getOrElse(WireContent(None, None, None, None, None, None))
      // A format the venue bills in the title ("ATMOS: Michael") is a tag, as the per-showing flags are.
      val (title, billedFormat) = FormatTags.extractFormatTags(billed)
      Showing(
        title          = title,
        originalTitle  = content.name.filter(_ != title),
        catalogueId    = wire.movieKey.map(SiteFilmId(_)),
        runtimeMinutes = content.duration.filter(_ > 0),
        premiere       = content.premiereDate.flatMap(d => TimeValue.of(LocalDate.parse(d.take(10)))),
        trailerUrl     = content.trailerUrl,
        posterUrl      = content.posterImageUrl,
        ageRating      = content.ageRating.flatMap(age => AgeRating.normalize(s"FSK $age")),
        dateTime       = instant.atZone(Zone).toLocalDateTime,
        bookingUrl     = wire.onlineTicketUrl,
        format         = (formatTokens(wire) ++ billedFormat).distinct
      )
    }

  /** Cineamo's per-showing format flags, as the tokens Filmstarts emits for the same formats. */
  private val FormatFlags: List[(String, String)] = List(
    "isThreeDimensional" -> "3D",
    "isImax"             -> "IMAX",
    "is4DX"              -> "4DX",
    "isScreenX"          -> "SCREENX",
    "isDbox"             -> "DBOX",
    "isDolbyAtmos"       -> "ATMOS",
    "isInfinityVision"   -> "INFINITY"
  )

  /** Format tokens, then the language version: a subtitled showing is OmU (German
   *  subtitles) or OmeU (English); an original-language one without subtitles is OV.
   *  A German film or a dub is the unmarked default, as on Filmstarts. */
  def formatTokens(js: JsValue): List[String] = js.asOpt[WireShowing].fold(Nil: List[String])(formatTokens)

  private def formatTokens(wire: WireShowing): List[String] = {
    val screen = FormatFlags.collect { case (name, token) if wire.flags.contains(name) => token }
    val version =
      if (wire.flags.contains("isSubtitled") || wire.subtitledLanguage.isDefined)
        List(if (wire.subtitledLanguage.contains("eng")) "OmeU" else "OmU")
      else if (wire.flags.contains("isOriginalLanguage") && !wire.originalLanguage.contains("deu")) List("OV")
      else Nil
    screen ++ version
  }

  /** One row per film the venue titles alike, showtimes de-duplicated and in time order;
   *  a mystery screening ("Sneak Preview") names no film and is left out, as is a reading, gig or day pass
   *  the venue sells beside its films (`NonMovieEventClassifier.isNonScreening`). */
  private[common] def toMovies(showings: Seq[Showing], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
    SlotsToMovies.fold(showings.filterNot(s => NonMovieEventClassifier.isNonScreening(s.title)), _.title,
      (s: Showing) => Showtime(s.dateTime, s.bookingUrl, None, s.format), SlotsToMovies.byTimeBookingAndFormat) {
      (title, same, showtimes) =>
        val premiere = same.flatMap(_.premiere).headOption
        val year     = premiere.flatMap(filmYear(_, title, today))
        CinemaMovie(
          movie       = Movie(title, runtimeMinutes = same.flatMap(_.runtimeMinutes).headOption, releaseYear = year,
                              originalTitle = same.flatMap(_.originalTitle).headOption,
                              releaseYearUpperBound = premiere.filter(_ => year.isEmpty).map(_.getYear)),
          cinema      = cinema,
          showtimes   = showtimes,
          externalIds = same.flatMap(_.catalogueId).headOption.map(CatalogueSource -> _.value).toMap,
          trailerUrl  = same.first.trailerUrl,
          posterUrl   = same.flatMap(_.posterUrl).headOption,
          ageRating   = same.flatMap(_.ageRating).headOption
        )
    }

  /** The year a German premiere states about the film: a film opening now opens in its own year, give or take one, so a
   *  RECENT premiere ([[ReReleaseBilling.recent]]) billed as no re-release is its year; an older one dates the film's
   *  German release, which trails a classic by any number of years (Rope 1963 for 1948, Vertigo 1959 for 1958), and
   *  states none — as Multikino's Polish release date and Odeon's re-release date state none. It still bounds the film:
   *  no film premieres before it is made, so the premiere's year stays as `releaseYearUpperBound` (King Kong's 1933
   *  premiere rules out the 2005 remake without dating the film). */
  private[common] def filmYear(premiere: LocalDate, title: String, today: LocalDate): Option[Int] =
    Option.when(ReReleaseBilling.recent(premiere, today) && !ReReleaseBilling.bills(title))(premiere.getYear)

  /** The catalogue-id source a Cineamo listing's film record is filed under. */
  val CatalogueSource: String = services.identity.vocabulary.CatalogueSources.Cineamo

}
