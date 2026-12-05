package services.cinemas.uk

import java.time.{LocalDate, OffsetDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import org.jsoup.parser.Parser
import services.cinemas.common.{AgeRating, OnlyMovieEventsFilter, ScraperParse, SlotsToMovies, SingleSiteScraper}
import services.titles.BbfcCertificate
import tools.Whitespace.collapsedSpaces
import tools.{HttpFetch, HttpRead}

/**
 * Ticketsolve — the box office of arts centres in Wales, Northern Ireland and the
 * north of England (Theatr Mwldan Cardigan, the Nerve Centre Derry, Pocklington Arts
 * Centre). Flicks lists them with no times, while Ticketsolve publishes each client's
 * whole programme as one public XML feed at `https://<client>.ticketsolve.com/shows.xml`:
 *
 * {{{
 * <venues><venue id="…"><name><![CDATA[Mwldan 1]]></name><shows>
 *   <show id="…"><name><![CDATA[Sense and Sensibility (U)]]></name>
 *     <event_category>Cinema 2D / Sinema 2D</event_category>
 *     <url>https://mwldan.ticketsolve.com/shows/…/events</url>
 *     <images><image><url size="large">…</url></image></images>
 *     <events><event id="…">
 *       <date_time_iso format="ISO 8601" zone="GMT">2026-10-16T19:30:00+01:00</date_time_iso>
 *       <venue_layout>Mwldan 1</venue_layout><status>available</status>
 *       <url>https://mwldan.ticketsolve.com/shows/…/events/…</url>
 *     </event></events></show>…
 * }}}
 *
 * One request is the venue's whole scrape, every date it sells (Mwldan: eight months).
 *
 * WHICH SHOWS ARE FILMS. Each client names its own `event_category`, so the rule is its
 * own filing: a category naming film or cinema — "Film", "Cinema 2D / Sinema 2D",
 * "Event Cinema", "Access - Cinema Subtitled" — or a broadcast, the opera, ballet and
 * theatre relays, however the client words it (Theatr Colwyn's NT Live is "Recorded Live";
 * Mwldan's "Live Broadcast Events / Achlysuron Darlledu Byw": all 27
 * on 2026-10-12 are NT Live, Royal Ballet & Opera, Met Opera or Exhibition on Screen; its
 * gigs are filed apart, as "Live TM / TM Byw") — or a film society, which may file under
 * its acronym alone (Mwldan's "TMFS / CFFTM", Theatr Mwldan Film Society / Cymdeithas Ffilm:
 * "Hen", "The President's Cake") — unless it files teaching about film (the
 * Nerve Centre's "BFI Film Academy" is online masterclasses) or a stage show the film word
 * only describes (Theatr Colwyn's "Movie musicals" is a touring song-and-dance show).
 * Whatever its category, a show the box office tags for Comscore, the cinema admissions
 * tracker, is a film or relay: Theatr Colwyn's "reports_comscorefilm" also marks the Disney
 * Junior screenings it files under "Children & Family" and the Paris ballet relays under
 * "Ballet"; Neuadd Dwyfor tags its "comscore". A certificate in the show's name is no sign of
 * a film where the client files the show — Mwldan's live shows carry them too ("Cardi Bach
 * 2026 (U)") — but it is the only sign on a show the client left uncategorised: Watershed's
 * "Preview: The Debut (15)". None of the recorded feeds' uncategorised gigs, talks or seat
 * sponsorships carries one, and a venue's age limit ("(18+)") is no certificate.
 *
 * A client that files its films under no category and tags no Comscore (David Lean Cinema Croydon, the Savoy Monmouth)
 * names the seating layout its screenings are booked in instead ([[Programme.InLayout]]): Croydon's screen is "David Lean
 * Cinema" beside its café's "Cafe", Monmouth's "Unreserved Seating" beside the stage's "Monmouth Savoy Current SP". The
 * [[OnlyMovieEventsFilter]] still drops a stray live show.
 *
 * @param client the Ticketsolve client name, the feed host's first label.
 * @param programme which of the client's shows are films.
 */
class TicketsolveClient(
  http:   HttpFetch,
  client: String,
  override val cinema: Cinema,
  today:  => LocalDate,
  programme: TicketsolveClient.Programme = TicketsolveClient.Programme.Filed
) extends SingleSiteScraper with OnlyMovieEventsFilter {

  import TicketsolveClient._

  private val feedUrl = TicketsolveClient.feedUrl(client)

  protected def siteUrl: String = feedUrl

  protected def fetchUnfiltered(): Seq[CinemaMovie] = parse(HttpRead.page(http, feedUrl), cinema, today, programme)
}

object TicketsolveClient {

  def feedUrl(client: String): String = s"https://$client.ticketsolve.com/shows.xml"

  /** Which of a client's shows are films. */
  sealed trait Programme
  object Programme {
    /** The client's own filing: its categories, Comscore tags and certificates in titles. */
    case object Filed extends Programme
    /** The events booked in this seating layout; every show is read. */
    final case class InLayout(layout: String) extends Programme
  }

  /** A category naming film or a relay, word-bounded: "Film", "Cinema 2D / Sinema 2D",
   *  "Event Cinema", "Access - Cinema Subtitled", "Live Broadcast Events", "Recorded Live",
   *  "Satellite Live". "Live" alone is no relay: it files the gigs too ("Live TM / TM Byw"). */
  private val FilmWord =
    """(?i)\b(films?|cinema|sinema|screens?|screenings?|movies?|broadcasts?|relays?|satellite|recorded\s+live)\b""".r

  /** A film society's acronym, which names no film word: "TMFS" in "TMFS / CFFTM". Upper
   *  case only, so it reads an acronym, not a word ending in "fs". */
  private val FilmSocietyAcronym = """\b[A-Z]{0,4}FS\b""".r

  /** …unless it files teaching about film rather than a screening ("BFI Film Academy"), or
   *  a stage show the film word only describes ("Movie musicals": a live cast singing film songs). */
  private val NotAScreening = """(?i)\b(academy|courses?|workshops?|masterclass(es)?|talks?|musicals?)\b""".r

  private def isFilmCategory(category: String): Boolean =
    (FilmWord.findFirstIn(category).isDefined || FilmSocietyAcronym.findFirstIn(category).isDefined) &&
      NotAScreening.findFirstIn(category).isEmpty

  /** A tag reporting the show's admissions to Comscore: "comscore", "reports_comscorefilm". */
  private def reportsToComscore(show: Element): Boolean =
    show.select("> tags > tag").asScala.exists(_.text.toLowerCase(Locale.ROOT).contains("comscore"))

  private def isFiled(show: Element): Boolean = reportsToComscore(show) || (child(show, "event_category") match {
    case Some(category) => isFilmCategory(category)
    case None           => child(show, "name").exists(TitleCertificate.findFirstIn(_).isDefined)
  })

  private def isFilm(show: Element, programme: Programme): Boolean = programme match {
    case Programme.Filed => isFiled(show)
    case _               => true   // an in-layout programme is judged event by event ([[isScreening]])
  }

  /** Whether the event is one of the programme's: only a layout names events, not shows. */
  private def isScreening(event: Element, programme: Programme): Boolean = programme match {
    case Programme.InLayout(name) => child(event, "venue_layout").exists(_.equalsIgnoreCase(name))
    case _                        => true
  }

  /** "Sense and Sensibility (U)", "Hay Fever (12A tbc)", "Manon (15 As Live)": the BBFC
   *  certificate the box office appends to the title — not a venue's age limit, "(18+)". Watershed
   *  tails it with a short upper-case box-office code ("Fatherland (12A) S", "(18) CTBA"), which
   *  goes with it. */
  private val TitleCertificate = s"""\\s*\\(\\s*(${BbfcCertificate.alternation(BbfcCertificate.Public)})\\b(?!\\+)[^)]*\\)(?:\\s+[A-Z]{1,4})?\\s*$$""".r

  /** Event statuses that mean the screening is not happening. */
  private val Cancelled = Set("cancelled", "canceled", "postponed")

  private case class Slot(show: Element, title: String, certificate: Option[String], showtime: Showtime)

  /** The feed → one [[CinemaMovie]] per film with a screening from `today` on. A feed
   *  without its `<venues>` root throws: that is an error page, not an empty programme. */
  def parse(xml: String, cinema: Cinema, today: LocalDate, programme: Programme = Programme.Filed): Seq[CinemaMovie] = {
    val feed = Jsoup.parse(xml, "", Parser.xmlParser())
    require(feed.selectFirst("venues") != null, "no <venues> root in the Ticketsolve feed")

    val slots = for {
      show  <- feed.select("show").asScala.toSeq if isFilm(show, programme)
      category = child(show, "event_category").getOrElse("")
      name  <- child(show, "name").toSeq
      event <- show.select("events > event").asScala.toSeq
      if isScreening(event, programme)
      if !child(event, "status").map(_.toLowerCase(Locale.ROOT)).exists(Cancelled)
      start <- child(event, "date_time_iso").flatMap(s => Try(OffsetDateTime.parse(s).toLocalDateTime).toOption).toSeq
      if !start.toLocalDate.isBefore(today)
      title  = TitleCertificate.replaceFirstIn(name, "").collapsedSpaces if title.nonEmpty
    } yield Slot(show, title, TitleCertificate.findFirstMatchIn(name).map(_.group(1)), Showtime(
      dateTime   = start,
      bookingUrl = child(event, "url"),
      room       = child(event, "venue_layout"),
      format     = if (isSubtitled(category, event)) List("SUB") else Nil))

    SlotsToMovies.fold(slots, _.title, _.showtime) { (title, group, showtimes) =>
      val show        = group.head.show
      val name        = child(show, "name")
      val description = child(show, "description").map(Description.read(_, name.getOrElse(title)))
      val credit      = description.flatMap(_.credit)
      CinemaMovie(
        movie       = Movie(title, rawTitle = name.filterNot(_ == title), runtimeMinutes = credit.flatMap(_.runtime),
                            releaseYear = credit.flatMap(_.year), countries = credit.toSeq.flatMap(_.countries)),
        cinema      = cinema,
        posterUrl   = Option(show.selectFirst("images url[size=large]")).map(_.text.trim).filter(_.nonEmpty),
        filmUrl     = child(show, "url"),
        synopsis    = description.flatMap(_.synopsis),
        director    = credit.toSeq.flatMap(_.director),
        cast        = description.toSeq.flatMap(_.cast),
        showtimes   = showtimes,
        externalIds = Option(show.attr("id")).filter(_.nonEmpty).map("ticketsolve" -> _).toMap,
        trailerUrl  = properties(show).collectFirst { case (_, value) if Video.findFirstIn(value).isDefined => value },
        ageRating   = group.flatMap(_.certificate).headOption.orElse(propertyCertificate(show)).flatMap(AgeRating.normalize)
      )
    }
  }

  /** A show's description: the credits block a client heads it with, read and taken off, and the prose left as the
   *  synopsis. The Guildhall Cinema Gloucester (2026-12-05) opens each film's on the title as a heading, then
   *  "Dir: Anton Corbijn | UK, USA, Switzerland, Italy | 2026 | 106 mins" ("Directed by: Frank Capra | USA | 1946 | 130 mins")
   *  and "Cast | Helen Mirren, Alden Ehrenreich, …"; each relay's on its role list ("Cast: Floria Tosca ALEKSANDRA KURZAK, …")
   *  and creatives ("Music GIACOMO PUCCINI, Conductor …", "Creatives: …", "Choreography …"). A role list names no film
   *  cast and a stage director no film director, so a relay's block is only taken off. */
  private[uk] final case class Description(synopsis: Option[String], credit: Option[Credit], cast: Seq[String])
  private[uk] final case class Credit(director: Seq[String], countries: Seq[String], year: Option[Int], runtime: Option[Int])

  private[uk] object Description {
    // "Music"/"Choreography" head a block only before a name in capitals: "Music lovers will …" is prose.
    private val CreditsParagraph =
      """(?u)^(?:(?i:dir(?:ected by)?\s*:|cast\s*[:|]|creatives\s*:)|(?:Music|Choreography)\s+\p{Lu}{2})""".r
    private val DirectorLine     = """(?iu)^dir(?:ected by)?\s*:\s*(.+)$""".r
    private val CastLine         = """(?iu)^cast\s*\|\s*(.+)$""".r
    private val Minutes          = """(?iu)^(\d{2,3})\s*mins?\b.*$""".r
    private val Year             = """(?:18|19|20)\d{2}"""

    def read(html: String, name: String): Description = {
      val doc     = Jsoup.parse(html)
      val heading = (text: String) => text.equalsIgnoreCase(name.collapsedSpaces)
      val credits = doc.select("p, h1, h2, h3, h4, h5, h6").asScala.toSeq
        .map(block => block -> block.text.replace('\u00a0', ' ').collapsedSpaces)
        .filter(_._2.nonEmpty)
        .takeWhile { case (_, text) => heading(text) || CreditsParagraph.findFirstIn(text).isDefined }
      credits.foreach(_._1.remove())
      val lines = credits.map(_._2)
      Description(
        synopsis = Some(doc.text.trim).filter(_.nonEmpty),
        credit   = lines.collectFirst { case DirectorLine(line) => credit(line) },
        cast     = lines.collectFirst { case CastLine(names) => ScraperParse.commaItems(names) }.getOrElse(Nil))
    }

    /** "Anton Corbijn | UK, USA, Switzerland, Italy | 2026 | 106 mins": the director's names, then the facts in any order. */
    private def credit(line: String): Credit = {
      val segments = line.split("\\|").iterator.map(_.trim).filter(_.nonEmpty).toSeq
      val items    = segments.drop(1).flatMap(ScraperParse.commaItems)
      Credit(
        director  = segments.headOption.toSeq.flatMap(ScraperParse.commaItems),
        countries = items.filter(CountryNames.isCountry),
        year      = items.find(_.matches(Year)).map(_.toInt),
        runtime   = items.collectFirst { case Minutes(minutes) => minutes.toInt })
    }
  }

  /** A trailer is a property whose value is a YouTube link, whatever the client names it ("YouTube", "Trailer", "video",
   *  "Rhaglun/Trailer", or the film's own title): each client words its properties as it likes. */
  private val Video = """^https?://(?:www\.)?(?:youtube\.com/watch|youtu\.be/)\S+$""".r

  /** The show's certificate property ("Film Certificate", "certificate", "Cert"), where its name carries none. */
  private val CertificateProperty = """(?i)^(?:film\s+)?cert(?:ificate)?$""".r

  /** The show's `<properties>`: each property's name and value. */
  private def properties(show: Element): Seq[(String, String)] =
    show.select("> properties > property").asScala.toSeq.flatMap(p => for {
      name  <- child(p, "name")
      value <- child(p, "value")
    } yield name -> value)

  private def propertyCertificate(show: Element): Option[String] =
    properties(show).collectFirst { case (name, value) if CertificateProperty.findFirstIn(name).isDefined => value }

  /** Subtitled by the show's category ("Access - Cinema Subtitled") or by the event's own flag: Mwldan's
   *  `<event_attribute>` "Subtitled", Watershed's `<comment>` "This screening has descriptive subtitles". */
  private def isSubtitled(category: String, event: Element): Boolean =
    (category +: Seq("event_attribute", "comment").flatMap(child(event, _))).exists(ScraperParse.mentionsSubtitles)

  /** The trimmed text of the element's own child named `tag`, not a descendant's: a
   *  show's `<name>` and `<url>`, never its events'. */
  private def child(el: Element, tag: String): Option[String] =
    el.children.asScala.find(_.tagName == tag).map(_.text.trim).filter(_.nonEmpty)
}
