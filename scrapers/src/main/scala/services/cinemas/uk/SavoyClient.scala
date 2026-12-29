package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import models.CountryNames
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import org.jsoup.parser.Parser
import play.api.libs.json.Json
import SavoyWire.given
import services.cinemas.common.{AgeRating, ListingLedger, ListingPages, OnlyMovieEventsFilter, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, SingleSiteScraper, SlotsToMovies, VenueCategory}
import tools.Whitespace.collapsedSpaces
import tools.{HttpFetch, HttpRead}

/**
 * Savoy Systems — the UK independent-cinema ticketing platform whose venue sites are
 * served by a Delphi web app at `<venue host>/<Venue>.dll/` (Phoenix East Finchley is
 * `https://www.phoenixcinema.co.uk/PhoenixCinemaLondon.dll/`). Flicks lists some of
 * these venues with no times at all (Phoenix has never had one from it), while the
 * venue's own site carries the whole programme.
 *
 * The `WhatsOn` page is server-rendered, and every Savoy template embeds the WHOLE
 * programme in it as one script literal the page's own filters then render:
 *
 * {{{
 * var Events = {"Events":[{"ID":635683,"Title":"Pressure","TypeDescription":"Film",
 *   "RunningTime":101,"Year":"2026","Director":"Anthony Maras","Cast":"Andrew Scott, …",
 *   "Rating":"<img … alt=\"BBFC Rating: (15)\"/>","ImageURL":"…","URL":"…WhatsOn?f=635683",
 *   "Performances":[{"StartDate":"2026-10-15","StartTime":"1830","AuditoriumName":"Screen 1",
 *     "SU":"N","URL":"Booking?Booking=…TcsPerformance_635690…","IsOpenForSale":true}]}]};
 * }}}
 *
 * One request is the venue's whole scrape, every date it sells (Phoenix: eight months
 * ahead). Savoy is cinema ticketing, and most of its venues' events are screenings —
 * opera and ballet relays, NT Live, a silent film with a live score included — but a
 * venue that is also its town's stage sells its tribute acts, pantos and talks through it
 * too, and files each under its own category: `TypeDescription` ("Live Music", "Theatre"),
 * which [[VenueCategory]] reads, dropping the live shows (Regal Stowmarket's "Sods
 * Presents: Pinocchio", a Garth Brooks tribute act). The [[OnlyMovieEventsFilter]] still
 * drops a stray live gig a venue files as a film.
 *
 * BOOKING-ONLY VENUES. Some venues keep their own site elsewhere and use Savoy only
 * to sell tickets (Ilkley Cinema's box office is `book.ilkleycinema.co.uk`). Their
 * `WhatsOn` is an empty shell without the literal; the programme is the box office's
 * root page instead, server-rendered as one block per film:
 *
 * {{{
 * <h2 class="title"><a href="…TcsProgramme_12591345">Sense and Sensibility</a> (12A)</h2>
 * <tr><td class="PeformanceListDate">Monday 12 Oct 2026</td><td/>
 *   <td class="PeformanceListTimes"><span class="StartTimeAndStatus">
 *     <a class="Button" href="…TcsPerformance_12626215.TcsSection_523880">16:00</a></span>…
 * }}}
 *
 * Templates differ in the heading's tag and class and in whether the time is the
 * button's text ("16:00") or precedes it ("3:30pm <a>Book</a>"), so the page is read
 * in document order: each titled `TcsProgramme_` link — or, where a template links
 * none (Wetherby), the block's `title` heading — names the film the date rows after it
 * belong to. [[SavoyClient.BoxOffice]] picks that page. Such a box office files its
 * events under category tabs ("Cinema", "Theatre", "Live Music" at The Beehive Honiton),
 * each a page listing its own: a venue with a live performance's tab has its tabs read
 * too, and the live shows dropped ([[VenueCategory]]).
 *
 * @param dllBase the venue's app root, ending in `.dll/`.
 * @param listing which page carries the programme: [[SavoyClient.WhatsOn]] on a full
 *                venue site, [[SavoyClient.BoxOffice]] on a booking-only one.
 */
class SavoyClient(
  http:    HttpFetch,
  dllBase: String,
  override val cinema: Cinema,
  today:   => LocalDate,
  listing: SavoyClient.Listing = SavoyClient.WhatsOn
) extends SingleSiteScraper with OnlyMovieEventsFilter {

  private val pageUrl = s"$dllBase${listing.page}"

  protected def siteUrl: String = pageUrl

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] =
    listing.read(http, dllBase, cinema, today)
}

object SavoyClient {

  /** The page a Savoy venue's programme is read from, and how. */
  sealed trait Listing {
    def page: String
    def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie]
    /** The venue's programme, read off its pages. */
    def read(http: HttpFetch, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      parse(HttpRead.page(http, s"$dllBase$page"), dllBase, cinema, today)
  }

  /** A full venue site: `WhatsOn`, the programme in its `var Events` literal. */
  case object WhatsOn extends Listing {
    val page = "WhatsOn"
    def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      SavoyClient.parse(html, dllBase, cinema, today)
    /** A template with no `var Events` literal renders one block per film instead ([[SavoyFilmBlocks]]), and the film
     *  pages of the films whose listed synopsis is cut short are read for the whole text. */
    override def read(http: HttpFetch, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
      val html = HttpRead.page(http, s"$dllBase$page")
      if !SavoyFilmBlocks.hasBlocks(html) then parse(html, dllBase, cinema, today)
      else {
        val pages = SavoyFilmBlocks.cutShort(html, dllBase).distinct
          .flatMap(url => ListingPages.readOptional("savoy-film")(HttpRead.page(http, url)).flatMap(SavoyFilmBlocks.fullSynopsis).map(url -> _)).toMap
        SavoyFilmBlocks.parse(html, dllBase, cinema, today, pages)
      }
    }
  }

  /** A booking-only host: the box office's root page, dated rows under each film. */
  case object BoxOffice extends Listing {
    val page = ""
    def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      parseBoxOffice(html, dllBase, cinema, today)
    /** The root page's programme, less the live shows its category tabs file ([[liveShowsFiled]]). */
    override def read(http: HttpFetch, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
      val html  = HttpRead.page(http, dllBase)
      val shows = liveShowsFiled(html, dllBase, url => ListingPages.readOptional("savoy-category")(HttpRead.page(http, url)))
      parseBoxOffice(html, dllBase, cinema, today).filterNot(movie => shows.get(movie.movie.title).exists(VenueCategory.filedAsLiveShow(_, movie)))
    }
  }

  /** Each title the box office's category tabs list, with the tabs listing it — read only where one tab files live
   *  performances ([[VenueCategory.namesLiveShow]]), and then only the tabs naming a performance or the screen, the rest
   *  ("Family", "External Events", "Buy Vouchers") telling nothing. A tab that cannot be read lists nothing: its events
   *  stay listed. */
  private[uk] def liveShowsFiled(root: String, dllBase: String, fetch: String => Option[String]): Map[String, Seq[String]] = {
    val tabs = Jsoup.parse(root, dllBase).select("a[href*=TcsWebTab_]").asScala.toSeq
      .map(a => a.text.collapsedSpaces -> a.attr("abs:href"))
      .filter { case (name, url) => url.nonEmpty && !url.contains("TcsProgramme_") && (VenueCategory.namesLiveShow(name) || VenueCategory.namesScreen(name)) }
      .distinct
    if !tabs.exists { case (name, _) => VenueCategory.namesLiveShow(name) } then Map.empty
    else tabs.flatMap { case (name, url) =>
      fetch(url).toSeq.flatMap(tab => Jsoup.parse(tab, dllBase).select(s"a[href*=TcsProgramme_], $LinklessTitle").asScala.flatMap(programmeOf))
        .map(_.title -> name)
    }.groupMap(_._1)(_._2)
  }

  /** The script literal holding the programme. */
  private val EventsAssignment = "var Events ="

  /** "BBFC Rating: (12A)" inside the rating image's alt text. */
  private val BbfcAlt = """BBFC Rating:\s*\(([^)]+)\)""".r

  private case class Slot(event: SavoyWire.Event, title: String, showtime: Showtime)

  /** The `WhatsOn` page → one [[CinemaMovie]] per titled event with a screening from
   *  `today` on. A page without the literal throws: that is a template change, not an
   *  empty programme. */
  def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val events = Json.parse(eventsLiteral(html)).as[SavoyWire.Programme].events.getOrElse(throw new IllegalStateException("the 'var Events' literal holds no Events array of objects"))
    val slots = for
      event <- events
      title <- titleOf(event).toSeq
      perf  <- event.performances
      when  <- startOf(perf).toSeq if !when.toLocalDate.isBefore(today)
    yield Slot(event, title, Showtime(
      dateTime   = when,
      bookingUrl = perf.url.filter(_.nonEmpty).map(u => if u.startsWith("http") then u else s"$dllBase$u"),
      room       = perf.room,
      format     = if perf.subtitled.contains("Y") then List("SUB") else Nil
    ))

    // the venue's own filing of each event: "Live Music", "Theatre" mark the live shows a mixed venue sells beside its films
    val filed = events.flatMap(event => titleOf(event).map(_ -> event.typeDescription.getOrElse(""))).groupMap(_._1)(_._2)
    SlotsToMovies.fold(slots, _.title, _.showtime) { (title, group, showtimes) =>
      val event = group.first.event
      def text(raw: Option[String]): Option[String] = raw.map(unescape).filter(_.nonEmpty)
      def names(raw: Option[String]): Seq[String] = text(raw).toSeq.flatMap(ScraperParse.commaItems)
      val credits = Credits.read(names(event.director), names(event.year), names(event.cast), names(event.country))
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = event.runningTime.filter(_ > 0),
          releaseYear    = text(event.year).flatMap(ScraperParse.yearIn).orElse(credits.year),
          countries      = credits.countries,
          genres         = text(event.genre).toSeq.flatMap(ScraperParse.listItems)   // "Action / Adventure", "Animation, Comedy": a venue that fills it in (Forum Hexham)
        ),
        cinema      = cinema,
        posterUrl   = text(event.imageUrl),
        filmUrl     = text(event.url),
        synopsis    = text(event.synopsis).flatMap(synopsisPastCredits),
        cast        = credits.cast,
        director    = credits.director,
        showtimes   = showtimes,
        externalIds = event.id.map(id => "savoy" -> id.toString).toMap,
        ageRating   = text(event.rating).flatMap(BbfcAlt.findFirstMatchIn(_)).flatMap(m => AgeRating.normalize(m.group(1).nn)) // `.nn`: the group is mandatory
      )
    }.filterNot(movie => VenueCategory.filedAsLiveShow(filed.getOrElse(movie.movie.title, Nil), movie))
  }

  /** An event's credits, read by what each field holds. A venue types its credits into the template's own
   *  fields, and one has them a field over: Savoy Corby's "Cast" holds the country ("USA"), its "Country" the
   *  actors and its "Year" the director (2026-10-12: Hocus Pocus, The Polar Express, Mockingjay Part 2). The tell
   *  is a "Cast" of nothing but countries, or an empty one beside a "Country" listing several names none of which
   *  is a country; then each field is read as the one it stands for. A bare year typed into a person's field
   *  (Phoenix East Finchley's Tenzing, "Cast":"2026" beside an empty "Year", 2026-10-13) names no person: it is the
   *  film's year. */
  private[uk] final case class Credits(director: Seq[String], cast: Seq[String], countries: Seq[String],
                                       year: Option[Int] = None)

  private[uk] object Credits {
    private val BareYear = """(?:18|19|20)\d{2}""".r

    def read(director: Seq[String], year: Seq[String], cast: Seq[String], country: Seq[String]): Credits = {
      val shifted = (cast.nonEmpty && cast.forall(CountryNames.isCountry)) ||
        (cast.isEmpty && country.size >= 2 && !country.exists(CountryNames.isCountry))
      val byField =
        if !shifted then Credits(director, cast, country)
        else Credits(
          director  = if director.nonEmpty then director else year.filter(ScraperParse.yearIn(_).isEmpty),
          cast      = country,
          countries = cast)
      val (directorYears, directors) = byField.director.partition(BareYear.matches)
      val (castYears, people)        = byField.cast.partition(BareYear.matches)
      byField.copy(director = directors, cast = people, year = (directorYears ++ castYears).headOption.map(_.toInt))
    }
  }

  /** An IMDb-style credits line heading a synopsis, its labels set apart by runs of spaces: The Ritz Workington's
   *  "Director : Chris Columbus    Writer: John Hughes    Stars: Macaulay Culkin, …    An eight-year-old…"
   *  (2026-11-16). The event's own Director and Cast fields carry the same credits. */
  private val CreditsHeading =
    """(?iu)^\s*(?:(?:directors?|directed\s+by|writers?|stars|starring|cast)\s*:[^\n]*?(?:\s{3,}|\n))+""".r

  /** The synopsis without the credits line heading it; none when nothing else is left. */
  private def synopsisPastCredits(synopsis: String): Option[String] =
    Some(CreditsHeading.replaceFirstIn(synopsis, "").trim).filter(_.nonEmpty)

  /** "Monday 12 Oct 2026" — the weekday is ignored. */
  private val RowDate = """(\d{1,2})\s+([A-Za-z]{3,})\s+(\d{4})""".r

  private val ProgrammeId = """TcsProgramme_(\d+)""".r

  /** "(12A)" or "(Cert.TBC)" after the title link. */
  private val Certificate = """\((?:Cert\.?\s*)?([^)]+)\)""".r

  /** A film's title heading that carries no `TcsProgramme_` link (Wetherby's template). */
  private val LinklessTitle = Seq("h1", "h2", "h3").map(h => s"$h.title:not(:has(a))").mkString(", ")

  /** The " / SHOWTIMES" the heading's own text ends on once its highlight span is gone. */
  private val TitleSuffix = """\s*/\s*$""".r

  private case class Programme(title: String, url: Option[String], id: Option[String],
                               certificate: Option[String], poster: Option[String], synopsis: Option[String])

  /** The booking-only root page → one [[CinemaMovie]] per film with a performance from
   *  `today` on. A row whose date cell is no date — a ticket product such as "Sponsor a
   *  Seat" filed among the films — is skipped. */
  def parseBoxOffice(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, dllBase)
    require(Option(page.selectFirst("#Detail.PerformanceList")).isDefined,
      "no '#Detail.PerformanceList' on the box office page — the Savoy template changed")
    val marks = page.select(s"a[href*=TcsProgramme_], $LinklessTitle, td.PeformanceListDate").asScala.toSeq
    val slots = marks.foldLeft((Option.empty[Programme], Vector.empty[(Programme, Showtime)])) {
      case ((current, acc), dateCell) if dateCell.hasClass("PeformanceListDate") =>
        (current, current.fold(acc)(programme => acc ++ rowShowtimes(programme, dateCell, today)))
      case ((current, acc), heading) => (programmeOf(heading).orElse(current), acc)
    }._2

    SlotsToMovies.fold(slots, _._1.title, _._2) { (title, group, showtimes) =>
      val programme = group.first._1
      val credit    = programme.synopsis.flatMap(CreditLine.read)
      CinemaMovie(
        movie       = Movie(
          title          = title,
          runtimeMinutes = credit.flatMap(_.runtime),
          releaseYear    = credit.flatMap(_.year),
          countries      = credit.toSeq.flatMap(_.countries)),
        cinema      = cinema,
        posterUrl   = programme.poster,
        filmUrl     = programme.url,
        synopsis    = credit.fold(programme.synopsis)(c => Some(c.rest).filter(_.nonEmpty)),
        director    = credit.toSeq.flatMap(_.director),
        showtimes   = showtimes,
        externalIds = programme.id.map("savoy" -> _).toMap,
        ageRating   = programme.certificate.flatMap(AgeRating.normalize)
      )
    }
  }

  /** The credit line a box office heads a synopsis with — Theatr Gwaun's "Director: Anthony Maras/UK,France,USA/2026/
   *  100’ In the tense 72 hours…", "Director: Bi Gan/2025/China/160’/Subtitles …" (2026-10-13) — read into the film's
   *  director, countries, year and running time, and off the synopsis. Its segments come in any order after the
   *  director's; a genre among them ("Biopic") is no country and is left. */
  private[uk] final case class CreditLine(director: Seq[String], countries: Seq[String], year: Option[Int],
                                          runtime: Option[Int], rest: String)

  private[uk] object CreditLine {
    private val Line = """(?s)^\s*Director:\s*([^’′]*?)/\s*(\d{2,3})\s*[’′']\s*(?:/\s*Subtitles\b)?\s*(.*)$""".r

    def read(synopsis: String): Option[CreditLine] = synopsis match {
      case Line(credit, minutes, rest) =>
        val facts = ScraperParse.creditFacts(credit.nn.split("/").map(_.trim).toSeq) // `.nn`: the bound group is mandatory
        Some(CreditLine(facts.director, facts.countries, facts.year, runtime = Some(minutes.nn.toInt), rest = rest.nn.trim)) // `.nn`: the pattern's groups bound here are mandatory
      case _ => None
    }
  }

  /** One date row's performances: each `StartTimeAndStatus` span's time on the row's day. */
  private def rowShowtimes(programme: Programme, dateCell: Element, today: LocalDate): Seq[(Programme, Showtime)] =
    for
      day  <- rowDate(dateCell.text).toSeq if !day.isBefore(today)
      span <- Option(dateCell.parent).toSeq.flatMap(_.select("span.StartTimeAndStatus").asScala)
      time <- ScrapeClock.meridiemClockIn(span.text).toSeq
    yield programme -> Showtime(
      dateTime   = day.atTime(time),
      bookingUrl = Option(span.selectFirst("a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      // A performance note such as "(Descriptive subtitles)": the box office's own subtitled
      // flag, which the `WhatsOn` literal carries as `"SU":"Y"`.
      format     = if ScraperParse.mentionsSubtitles(span.text) then List("SUB") else Nil)

  /** The film a `TcsProgramme_` link — or, where the template links none, the block's
   *  title heading ("Sense and Sensibility / SHOWTIMES") — names; `None` for an untitled
   *  (image) link, which leaves the film before it current. */
  private def programmeOf(mark: Element): Option[Programme] = {
    val link    = Option.when(mark.tagName == "a")(mark)
    val heading = link.fold(Some(mark))(a => Option(a.parent))
    val text    = link.fold(TitleSuffix.replaceFirstIn(mark.ownText, ""))(_.text)
    Some(text.collapsedSpaces).filter(_.nonEmpty).map { title =>
      val block = Option(mark.closest(".programme")).orElse(heading.flatMap(h => Option(h.parent)))
      Programme(
        title       = title,
        url         = link.map(_.attr("abs:href")),
        id          = link.flatMap(a => ProgrammeId.findFirstMatchIn(a.attr("href")).map(_.group(1).nn)), // `.nn`: the group is mandatory
        certificate = heading.flatMap(h => Certificate.findFirstMatchIn(h.ownText)).map(_.group(1).nn.trim), // `.nn`: the group is mandatory
        // The block's artwork, never an image inside a heading: Folkestone's Silver Screen
        // prints the BBFC certificate badge beside the title, and no artwork at all.
        poster      = block.flatMap(_.select("img[src]").asScala.find(image => Option(image.closest("h1, h2, h3, h4")).isEmpty))
          .flatMap(ScrapeImages.largestImageUrl),
        synopsis    = block.flatMap(b => Option(b.selectFirst(".synopsis"))).map(_.text.trim)
          .filter(s => s.nonEmpty && !s.equalsIgnoreCase("tbc"))
      )
    }
  }

  private def rowDate(text: String): Option[LocalDate] =
    RowDate.findFirstMatchIn(text).flatMap(m => ScrapeDates.englishDate(m.group(1).nn, m.group(2).nn, m.group(3).nn)) // `.nn`: the groups read here are mandatory

  /** The JSON object assigned to `var Events`, cut at its own closing brace: Play's parser
   *  rejects the `</script>` that follows it rather than stopping after one value. */
  private def eventsLiteral(html: String): String = {
    val at = html.indexOf(EventsAssignment)
    require(at >= 0, s"no '$EventsAssignment' literal in the page — the Savoy template changed")
    val start = html.indexOf('{', at)
    html.substring(start, endOfObject(html, start))
  }

  /** The index just past the `}` closing the object opened at `start`, skipping braces
   *  inside string literals (titles and synopses carry them). */
  private def endOfObject(s: String, start: Int): Int = {
    @annotation.tailrec
    def scan(i: Int, depth: Int, inString: Boolean): Int =
      if i >= s.length then throw new IllegalArgumentException("the 'var Events' literal never closes")
      else (s.charAt(i), inString) match {
        case ('\\', true)               => scan(i + 2, depth, inString)
        case ('"', _)                   => scan(i + 1, depth, !inString)
        case (_, true)                  => scan(i + 1, depth, inString)
        case ('{', _)                   => scan(i + 1, depth + 1, inString)
        case ('}', _) if depth == 1     => i + 1
        case ('}', _)                   => scan(i + 1, depth - 1, inString)
        case _                          => scan(i + 1, depth, inString)
      }
    scan(start, 0, inString = false)
  }

  private def titleOf(event: SavoyWire.Event): Option[String] =
    event.title.map(unescape).map(_.collapsedSpaces).filter(_.nonEmpty)

  /** "2026-10-15" + "1830" → 2026-10-15T18:30. */
  private def startOf(perf: SavoyWire.Performance): Option[LocalDateTime] =
    for
      day  <- perf.startDate
      hhmm <- perf.startTime.filter(_.matches("\\d{4}"))
      at   <- ScraperParse.isoDateTime(s"${day}T${hhmm.take(2)}:${hhmm.drop(2)}")
    yield at

  /** Savoy HTML-escapes its text fields inside the JSON ("Royal Ballet &amp; Opera"). */
  private def unescape(s: String): String = Parser.unescapeEntities(s, false).trim
}
