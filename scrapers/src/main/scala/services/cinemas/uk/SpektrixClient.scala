package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale
import java.util.regex.Pattern

import scala.util.matching.Regex

import models.*
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{CinemaScraper, ListingLedger, OnlyMovieEventsFilter, ScraperParse, SlotsToMovies, VenueCategory}
import services.titles.BbfcCertificate
import tools.Whitespace.collapsedSpaces
import tools.{HttpFetch, HttpRead, ReadOutcome, TimeValue}

/**
 * Spektrix — the box office most UK arts centres sell through (the ICA, Broadway
 * Nottingham, the Brewery Kendal, …). Flicks lists several of them with few or no times,
 * while Spektrix publishes every client's programme as public, unauthenticated JSON
 * keyed by the client's name:
 *
 *   1. `GET https://system.spektrix.com/<client>/api/v3/events?instanceStart_from=<today>`
 *      → the events with a performance from today on: `id`, `name`, `duration`,
 *        `imageUrl`, `webUrl`, `description`, and the client's own `attribute_*` fields.
 *   2. `GET https://system.spektrix.com/<client>/api/v3/instances?startFrom=<today>`
 *      → every performance from today on: `start` (venue wall-clock), `event.id`,
 *        `cancelled`, and the client's own `attribute_*` fields (the screen, often).
 *
 * Two requests are the venue's whole scrape, every date it sells. Without the date
 * filters both endpoints return the client's entire history (the ICA's is 3.4 MB of
 * events and an instance list that does not finish in 40 s).
 *
 * WHICH EVENTS ARE FILMS. An arts centre sells its cinema beside gigs, talks and
 * exhibition time-slots through the same client, and Spektrix has no standard field
 * saying which is which: each client files events under attributes of its own naming —
 * `attribute_Category: "Films"` (ICA), `attribute_EventType: "Cinema"` (Gala Durham),
 * `attribute_Genre1: "Screen"` (Lowther Pavilion), a boolean `attribute_Film: true`
 * (Broadway). So the rule is the box office's own filing, read generically: an event is
 * a film when one of its `attribute_*` values names film, cinema or screen, or a boolean
 * attribute so named is true, or it carries a film number for admissions reporting. A client that files nothing that way lists nothing here —
 * with no way to tell its films from its gigs, the venue is better served by its
 * Flicks fallback than by a guess. The [[OnlyMovieEventsFilter]] then drops a stray live
 * event or ticket product filed among the films.
 *
 * WHICH VENUE. Some clients sell several buildings (Gala Durham also sells the Consett
 * Empire; Leeds Heritage Theatres sells Hyde Park Picture House beside two theatres).
 * `venue` names the building as the client's own venue/site/location attribute spells
 * it, on the performance or on its event; `None` keeps every building.
 *
 * Credits, year, countries, genres, trailer, certificate, original title and running time are read when the client
 * keeps them in attributes named so (`attribute_DirectedBy`, `attribute_FilmDirector`,
 * `attribute_YearOfRelease`, `attribute_CountryOfOrigin`, `attribute_Country`, `attribute_Certificate`,
 * `attribute_AgeCertificate`, `attribute_OriginalLanguageTitle`, `attribute_RunningTime`,
 * `attribute_FilmDuration`, …).
 *
 * RUNNING TIME. The event's own `duration` is the performance's slot, not the film: Broadway
 * books Die Hard (132 min) for `duration: 152` with `attribute_FilmDuration: "132"`, the
 * twenty minutes of ads and trailers added on; Lighthouse Poole sets `duration: 0` and states
 * the film as text, `attribute_RunningTime: "1h 33m (plus ads and trailers)"`. So the film's
 * running-time attribute wins where it reads as the film's alone, and `duration` is the
 * fallback. A figure that includes an interval ("1hr 31mins (incl interval)"), is not settled
 * ("3h TBC") or does not read as a time at all states nothing: the slot `duration`, or no
 * runtime, stands rather than a guess.
 *
 * A client that is itself a cinema (Tyneside Cinema's `tynesidecinema` files its films under no attribute that says
 * "film": a film's `attribute_Medium` is "Live Action" or "Animated") sells nothing else, so [[SpektrixClient.Programme.EveryEventAFilm]] takes
 * every event for a film, the [[OnlyMovieEventsFilter]] and the ticket-product markers dropping what is no screening
 * (its "Name a Seat" listings).
 *
 * @param client the Spektrix client name, the first path segment of its API.
 * @param programme [[SpektrixClient.Programme.EveryEventAFilm]]: the client sells only this cinema, so every event is a film.
 */
class SpektrixClient(
  http:   HttpFetch,
  client: String,
  override val cinema: Cinema,
  today:  => LocalDate,
  venue:  Option[String] = None,
  programme: SpektrixClient.Programme = SpektrixClient.Programme.FilmsAmongOthers
) extends CinemaScraper with OnlyMovieEventsFilter {

  import SpektrixClient._

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(BaseUrl)
  override def sourceKey: Option[String] =
    Some(s"${CinemaScraper.urlKey(BaseUrl)}/$client${venue.fold("")(v => s"#$v")}")

  override protected def venueEventMarkers: Seq[Regex] = TicketProducts

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] = {
    val day       = today
    val events    = array(eventsUrl(client, day))
    val instances = array(instancesUrl(client, day))
    parse(events, instances, cinema, day, venue, programme, planVenues(events, instances))
  }

  /** The building of each plan (a room's seating) a venue-filtered client cannot place by an attribute ([[planIdsToPlace]]): the
   *  client's `venues` list and one small `plans/<id>` answer each. Nothing is asked of a client that names its buildings itself. */
  private def planVenues(events: JsArray, instances: JsArray): Map[SpektrixPlanId, String] =
    Some(planIdsToPlace(events, instances, programme)).filter(_.nonEmpty).filter(_ => venue.isDefined).fold(Map.empty[SpektrixPlanId, String]) { plans =>
      val names = array(venuesUrl(client)).value.collect { case o: JsObject => o }
        .flatMap(o => jsonText(o \ "id").zip(jsonText(o \ "name"))).toMap
      plans.flatMap { id =>
        val plan = HttpRead.jsonObject(http, planUrl(client, id))(ReadOutcome.Answered(_)).required
        jsonText(plan \ "venue" \ "id").flatMap(names.get).map(id -> _)
      }.toMap
    }

  private def array(url: String): JsArray =
    HttpRead.jsonArray(http, url)(ReadOutcome.Answered(_)).required
}

object SpektrixClient {

  /** What a Spektrix client sells: films among other events, or (a client that is itself a cinema) films alone. */
  enum Programme {
    case FilmsAmongOthers, EveryEventAFilm
  }

  val BaseUrl = "https://system.spektrix.com"

  def eventsUrl(client: String, from: LocalDate): String =
    s"$BaseUrl/$client/api/v3/events?instanceStart_from=$from"

  def instancesUrl(client: String, from: LocalDate): String =
    s"$BaseUrl/$client/api/v3/instances?startFrom=$from"

  def venuesUrl(client: String): String = s"$BaseUrl/$client/api/v3/venues"

  /** One plan (a room's seating): small, unlike the client's whole `plans` list (56 MB at On Fife). */
  def planUrl(client: String, planId: SpektrixPlanId): String = s"$BaseUrl/$client/api/v3/plans/$planId"

  /** The industry's film number a cinema's box office reports admissions under (`attribute_EDIFilmNumber`, Newbury Corn Exchange):
   *  an event whose number is all digits is a screening (an arts centre's stage shows say "N/A"), whatever it files itself under ("Alternative Content" for the relays). */
  private val FilmNumberAttribute = """(?i)attribute_edifilmnumber""".r

  /** The same as [[VenueCategory.namesFilm]], inside a camel-cased boolean attribute's name: `attribute_Film`,
   *  `attribute_EventCinema` (Broadway's opera and ballet relays). */
  private val FilmKey = """(?i)(film|cinema|screen|movie)""".r

  /** Attributes naming the building a performance is in: `attribute_Venue`,
   *  `attribute_Location`, `attribute_WebsiteLocation`, `attribute_Site`, `attribute_Sitename`
   *  — "site" only as the key's own word, so not `attribute_Website`,
   *  `attribute_TheatreWebsiteGenre` or `attribute_EDISiteNumber`. */
  private val VenueAttribute = """(?i)attribute_(\w*(?:venue|location)|site(?:name)?)""".r

  /** Instance attributes naming the screen a performance is in. */
  private val RoomAttribute = """(?i)attribute_(screen\w*|auditorium|room)""".r
  private val PlainVenueAttribute = """(?i)attribute_venue""".r

  private val DirectorAttribute = """(?i)attribute_(film)?(director|directedby)""".r
  private val CastAttribute     = """(?i)attribute_(film|topbilled)?cast(details)?""".r
  private val CountryAttribute  = """(?i)attribute_(film)?country(oforigin)?""".r
  private val YearAttribute     = """(?i)attribute_(film)?year(ofproduction|ofrelease)?""".r
  private val RatingAttribute   =
    """(?i)attribute_(film)?(certificate|certification|classification|rating|agerating|agecertificate|certificateageguidance)""".r
  /** The film's genres: `attribute_FilmGenre` (Brewery Arts), `attribute_FilmGenrePRIMARY` / `SECONDARY` (BEAM), `attribute_FilmSubGenre`
   *  (Courtyard), `attribute_Genre1` / `2` (Broadway, Leeds Heritage), `attribute_Genre` (Theatre Severn). Not a strand's
   *  `attribute_SubGenre` ("RBO", "MET") or the stage's `attribute_StageGenre`. Several clients file the film itself
   *  here ("Screen", "Film", "Cinema: Indie", "Event Cinema"): those words are the box office's filing, no genre ([[VenueCategory.namesFilm]]). */
  private val GenreAttribute = """(?i)attribute_(film(sub)?)?genre\d*(primary|secondary)?""".r
  /** A trailer the box office links: `attribute_VideoURL` (Brewery Arts), `attribute_TrailerLink` (MacRobert). */
  private val TrailerAttribute = """(?i)attribute_(video|trailer)(url|link)""".r
  private val OriginalTitleAttribute = """(?i)attribute_(film)?original(language)?title""".r
  /** The film's own running time: `attribute_RunningTime` (Lighthouse Poole), `attribute_FilmDuration` (Broadway,
   *  the Hippodrome), `attribute_Duration` (the ICA). Not Campus West's `attribute_ApproxRunningMinutes`, which is
   *  the slot again and says it is approximate. */
  private val RuntimeAttribute  = """(?i)attribute_(film)?(runningtime|duration)""".r

  /** A running time as a box office writes it: "106", "140 minutes", "2h", "1h 33m", "1hr 50 mins", then at most
   *  one parenthesised note ("(plus ads and trailers)", "(+short film, Q+A)"). */
  private val RunningTimeText =
    """(?i)\s*(?:(\d{1,2})\s*(?:h|hrs?|hours?)\.?(?:\s*(\d{1,2})\s*(?:m|mins?|minutes?)\.?)?|(\d{1,3})\s*(?:m|mins?|minutes?)?\.?)\s*(?:\(([^()]*)\))?\s*""".r

  /** A note saying the figure is not the film's alone, or not settled: "(incl interval)", "(including interval)". */
  private val NotTheFilmAlone = """(?i)\b(incl\w*|tbc|tba|approx\w*)\b""".r
  private val Bbfc              = s"""(?i)(?<!\\w)${BbfcCertificate.alternation(BbfcCertificate.Public)}(?!\\w)""".r

  /** What a box office files under its films that is not a screening: a bundle of
   *  tickets, a voucher, a membership, a season pass, a seat dedication, the hire of
   *  captioning glasses ("WatchWord Glasses", 48 "performances" at Old Market Hall), and
   *  a test listing named for its venue ("Test Walker Cinema"; one billed as a test event,
   *  "Website Test Event 2", the shared classifier drops). Matched on the lower-cased title. */
  private val TicketProducts: Seq[Regex] = Seq(
    """\bbundle(s)?\b""".r, """\bgift\s+(card|voucher)""".r, """\bmembership""".r, """\bseason\s+pass""".r,
    """\bname\s+a\s+seat\b""".r, """\bglasses\b""".r, """^test\b""".r
  )

  private case class Slot(event: JsObject, title: String, showtime: Showtime)

  def parse(events: JsArray, instances: JsArray, cinema: Cinema, today: LocalDate,
            venue: Option[String] = None, programme: Programme = Programme.FilmsAmongOthers, planVenues: Map[SpektrixPlanId, String] = Map.empty): Seq[CinemaMovie] = {
    val byId = filmEventsById(events, programme)

    val slots = for {
      instance <- instances.value.toSeq.collect { case o: JsObject => o }
      if !(instance \ "cancelled").asOpt[Boolean].contains(true)
      event    <- (instance \ "event" \ "id").asOpt[String].flatMap(byId.get).toSeq
      if venue.forall(isIn(_, instance, event, planVenues))
      title    <- jsonText(event \ "name").map(titleOf(_, event)).filter(_.nonEmpty).toSeq
      start    <- (instance \ "start").asOpt[String].flatMap(s => TimeValue.of(LocalDateTime.parse(s))).toSeq
      if !start.toLocalDate.isBefore(today)
    } yield Slot(event, title, Showtime(dateTime = start, bookingUrl = webUrl(event), room = roomOf(instance, venue)))

    SlotsToMovies.fold(slots, _.title, _.showtime) { (title, group, showtimes) =>
      val event = group.first.event
      val (director, year) = directorAndYear(attribute(event, DirectorAttribute), attribute(event, YearAttribute))
      CinemaMovie(
        movie = Movie(
          title          = title,
          rawTitle       = jsonText(event \ "name").filterNot(_ == title),
          runtimeMinutes = attribute(event, RuntimeAttribute).flatMap(runtimeIn)
                             .orElse((event \ "duration").asOpt[Int].filter(_ > 0)),
          releaseYear    = year.flatMap(ScraperParse.yearIn),
          countries      = attribute(event, CountryAttribute).toSeq.flatMap(ScraperParse.listItems),
          genres         = attributes(event, GenreAttribute).flatMap(ScraperParse.listItems).filterNot(VenueCategory.namesFilm).distinct,
          originalTitle  = attribute(event, OriginalTitleAttribute).map(_.collapsedSpaces)
                             .filterNot(_.equalsIgnoreCase(title))
        ),
        cinema      = cinema,
        posterUrl   = jsonText(event \ "imageUrl"),
        filmUrl     = webUrl(event),
        synopsis    = jsonText(event \ "description").flatMap(synopsisOf),
        cast        = names(attribute(event, CastAttribute)),
        director    = names(director),
        showtimes   = showtimes,
        externalIds = (event \ "id").asOpt[String].map("spektrix" -> _).toMap,
        trailerUrl  = attributes(event, TrailerAttribute).find(_.toLowerCase(Locale.ROOT).startsWith("http")),
        ageRating   = attributes(event, RatingAttribute).flatMap(Bbfc.findFirstIn).headOption.orElse(certificateOf(title))
                        .map(_.toUpperCase(Locale.ROOT))
      )
    }
  }

  /** The events the box office files as films — none, when it files nothing that way
   *  (see the class doc). */
  def filmsOf(events: Seq[JsObject]): Seq[JsObject] = events.filter(filedAsFilm)

  private def filedAsFilm(event: JsObject): Boolean =
    event.fields.exists {
      case (FilmNumberAttribute(), JsString(value)) if value.trim.matches("""\d+""") => true
      case (key, JsString(value)) => key.startsWith("attribute_") && VenueCategory.namesFilm(value)
      case (key, JsTrue)          => key.startsWith("attribute_") && FilmKey.findFirstIn(key.stripPrefix("attribute_")).isDefined
      case _                      => false
    }

  private def filmEventsById(events: JsArray, programme: Programme): Map[String, JsObject] = {
    val all = events.value.toSeq.collect { case o: JsObject => o }
    (if (programme == Programme.EveryEventAFilm) all else filmsOf(all)).flatMap(e => (e \ "id").asOpt[String].map(_ -> e)).toMap
  }

  /** Whether the performance is in `venue`: the building its own attribute names, else its event's, else (a client that files
   *  none, On Fife) the building of the plan it is booked in. */
  private def isIn(venue: String, instance: JsObject, event: JsObject, planVenues: Map[SpektrixPlanId, String]): Boolean =
    Some(venuesNamed(instance)).filter(_.nonEmpty).orElse(Some(venuesNamed(event)).filter(_.nonEmpty))
      .getOrElse(planOf(instance).flatMap(planVenues.get).toSeq).exists(_.equalsIgnoreCase(venue))

  /** The plans of the film performances that name no building by an attribute: the ones whose building is read off the plan. */
  def planIdsToPlace(events: JsArray, instances: JsArray, programme: Programme): Seq[SpektrixPlanId] = {
    val byId = filmEventsById(events, programme)
    (for {
      instance <- instances.value.toSeq.collect { case o: JsObject => o }
      event    <- (instance \ "event" \ "id").asOpt[String].flatMap(byId.get)
      if venuesNamed(instance).isEmpty && venuesNamed(event).isEmpty
      plan     <- planOf(instance)
    } yield plan).distinct
  }

  private def planOf(instance: JsObject): Option[SpektrixPlanId] = (instance \ "planId").asOpt[String].map(SpektrixPlanId(_))

  private def venuesNamed(o: JsObject): Seq[String] = o.fields.collect {
    case (VenueAttribute(_), JsString(value)) if value.trim.nonEmpty => value.trim
  }.toSeq

  /** The event's name without the building tag a multi-venue box office bills it under:
   *  Gala Durham lists "Verity (15) (Gala)" with `attribute_Sitename: "Gala"`. Left on,
   *  the tag is noise in the title — and "(Gala)" reads to the live-event filter as a
   *  gala night, which dropped every Gala film. */
  private def titleOf(name: String, event: JsObject): String =
    venuesNamed(event).foldLeft(name) { (title, site) =>
      title.replaceAll(s"(?i)\\s*\\(${Pattern.quote(site)}\\)", "")
    }.collapsedSpaces

  /** A box office's facts sheet heading a description, one "Label: value" line each (or Worthing's two booking lines) — DCA's festival films open
   *  "Director: … / Country: … / Year: … / Duration: … / Certificate: … / Distributor: … / Pricing: … / Ads &
   *  trailers: No" (The Everest Dream, 2026-10-13) before the film's own words. */
  private val FactLine =
    """(?iu)^\s*(?:(?:director|directed\s+by|country|year|duration|running\s+time|runtime|certificate|cert|distributor|""" +
      """pricing|price|ads\s*&\s*trailers|language|subtitles|cast|starring|format)\s*:|""" +
      // Worthing's booking sheet: "15 - 2h32m" or "2h20m - 12A - Ballet" (certificate, running time), "WW - Yes" (worldwide release)
      """(?:u|pg|12a?|15|18|r18)(?:\s*\(tbc\))?\s+-\s+\d+\s*h|\d+\s*h\s*(?:\d+\s*m)?\s+-\s+(?:u|pg|12a?|15|18|r18)\b|ww\s*-).*$"""

  /** A "Synopsis:" heading on a line of its own: a relay's description lists its "Cast:" and "Creatives:" first and
   *  heads the story so (Taunton Brewhouse's RBO Live - Carmen, 2026-10-13). */
  private val SynopsisHeading = """(?iu)^[\s ]*synopsis[\s ]*:[\s ]*$"""

  /** The description's own words: what follows its "Synopsis:" heading when it has one, else the description without
   *  the facts sheet heading it; none when nothing is left. */
  private def synopsisOf(description: String): Option[String] = {
    val lines = description.linesIterator.toSeq
    val heading = lines.indexWhere(_.matches(SynopsisHeading))
    val sheet   = lines.takeWhile(line => line.replace(' ', ' ').trim.isEmpty || line.matches(FactLine))
    if (heading < 0 && !sheet.exists(_.matches(FactLine))) Some(description)
    else Some(lines.drop(if (heading >= 0) heading + 1 else sheet.size).mkString("\n").replace(' ', ' ').trim)
      .filter(_.nonEmpty)
  }

  /** The certificate a box office bills in the event's name, "Miracle on 34th Street (U)" (On Fife, which keeps none in an attribute). */
  private val BilledCertificate = s"""(?i)\\(\\s*(${BbfcCertificate.alternation(BbfcCertificate.Public)})\\s*\\)\\s*$$""".r

  private def certificateOf(title: String): Option[String] = BilledCertificate.findFirstMatchIn(title).map(_.group(1))

  private val BareYear = """\s*(?:18|19|20)\d{2}\s*""".r

  /** The director and year attributes, each read by what it holds: BEAM Hertford types Dune's a field over —
   *  `attribute_Director: "2021"`, `attribute_YearOfRelease: "Denis Villeneuve"` (2026-11-16) — so a director that
   *  is a bare year beside a year that holds none is read the other way round, and a bare year names no director. */
  private def directorAndYear(director: Option[String], year: Option[String]): (Option[String], Option[String]) =
    if (director.exists(BareYear.matches) && !year.exists(ScraperParse.yearIn(_).isDefined)) (year, director)
    else (director.filterNot(BareYear.matches), year)

  private def attributes(o: JsObject, key: Regex): Seq[String] =
    o.fields.collect { case (key(_*), JsString(value)) if value.trim.nonEmpty => value.trim }.toSeq

  private def attribute(o: JsObject, key: Regex): Option[String] = attributes(o, key).headOption

  /** The minutes a running-time attribute states for the film alone; None when it states anything else (see the
   *  class doc). */
  def runtimeIn(text: String): Option[Int] = text match {
    case RunningTimeText(hours, minutes, bare, note) if !Option(note).exists(NotTheFilmAlone.findFirstIn(_).isDefined) =>
      Option(bare).map(_.toInt)
        .orElse(Option(hours).map(h => h.toInt * 60 + Option(minutes).fold(0)(_.toInt)))
        .filter(m => m > 0 && m <= 600)
    case _ => None
  }

  private def names(value: Option[String]): Seq[String] =
    value.toSeq.flatMap(_.split("[,;]")).map(_.trim).filter(_.nonEmpty)

  private def webUrl(event: JsObject): Option[String] =
    jsonText(event \ "webUrl").filter(_.toLowerCase(Locale.ROOT).startsWith("http"))

  /** The screen, else the performance's venue attribute when that names a room inside
   *  the building ("Cinema 2" at the ICA) rather than the building itself. */
  private def roomOf(instance: JsObject, venue: Option[String]): Option[String] =
    attribute(instance, RoomAttribute).orElse(
      attribute(instance, PlainVenueAttribute).filterNot(v => venue.exists(_.equalsIgnoreCase(v))))
}
