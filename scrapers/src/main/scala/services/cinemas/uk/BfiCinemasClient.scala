package services.cinemas.uk

import java.net.URLDecoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Duration, LocalDate}

import scala.jdk.CollectionConverters.*
import scala.util.matching.Regex

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{CinemaScraper, ListingLedger, OnlyMovieEventsFilter, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, SingleSiteScraper, SlotsToMovies}
import services.titles.BbfcCertificate
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * The BFI's two London venues on its cinemas site — BFI Southbank's four NFT screens and the BFI IMAX at Waterloo
 * ([[BfiCinemasClient.Site]]), which Flicks lists with no times. The BFI's
 * box office (`whatson.bfi.org.uk`) refuses our requests, but its new cinemas site,
 * `cinemas.bfi.org.uk`, is server-rendered and answers. It is the BFI's own pre-launch
 * build (served `noindex`, not yet linked from bfi.org.uk, its Sentry tag flipping between
 * "staging" and "production" while it is deployed), so it may move; the venue keeps Flicks
 * as its fallback, so if it does, nothing is lost that Flicks had.
 *
 * Two kinds of page:
 *
 *   1. `GET /whats-on/show-list-page.partial?page=N` — 24 film cards a page, from 1 until
 *      a page has none: title, `/whats-on/<slug>`, synopsis, runtime (`PT1H47M`), year,
 *      image, BBFC badge.
 *   2. `GET /whats-on/<slug>` — the film's performances in `section#shows`, under a heading
 *      per day:
 *      {{{
 *      <h3>Fri 23 Oct</h3>
 *      <div class="performanceDetails" data-ga-vanue="BFI Southbank" …>
 *        <a href="https://whatson.bfi.org.uk/Online/login.asp?…" aria-label="20:40 Friday 23 October NFT3">20:40</a>
 *        … <p>NFT3</p>
 *      }}}
 *      A sold-out performance draws `<button class="disabled">18:00</button>` instead of the
 *      link — no booking URL, no label — and is kept, as a sold-out showing is still showing
 *      (Ghosts: The Possession of Button House's only one, 2026-10-12). So the day is read off
 *      the heading, which carries no year and is placed by [[ScrapeDates.upcomingDate]], the
 *      time off the link or button, and the screen off its own line. (Some pages also carry a
 *      `<bfi-calendar>` with ISO times, but not all: Deep Cover's seven performances are only
 *      in the blocks.)
 *
 * About 125 requests a scrape (118 films and seven list pages on 2026-10-12, seven weeks
 * ahead), the film pages read [[BfiCinemasClient.FilmPagesAtOnce]] at a time; one that
 * fails drops only its film and leaves the listing incomplete. One site sells both venues (and the talks in the
 * Reuben Library), so each client keeps only the performances whose venue is its [[BfiCinemasClient.Site]], on one of
 * that venue's screens; the two read the site through one [[BfiProgramme]] (held in memory, parsed, a few minutes), so a
 * round's second venue asks the BFI for nothing and nothing is written to the database. A performance's format is the site's `data-ga-show-format`
 * ([[BfiCinemasClient.formatsOf]]).
 */
class BfiCinemasClient(
  programme: BfiProgramme,
  override val cinema: Cinema,
  site:  BfiCinemasClient.Site,
  clock: () => java.time.Instant,
  today: => LocalDate
) extends SingleSiteScraper with OnlyMovieEventsFilter {

  import BfiCinemasClient.*

  protected def siteUrl: String = s"$BaseUrl/whats-on"

  /** One site sells both venues: what tells their listings apart is the venue. */
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(siteUrl)}#${site.venue}")

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] = {
    val read = programme.read(clock(), today)
    films(read.cards, read.pages(site), cinema)
  }
}

object BfiCinemasClient {

  /** The list pages' cards, each page's in turn, less any card an earlier page already listed. */
  def newCards(pages: Seq[Seq[Card]]): Vector[Card] =
    pages.foldLeft(Vector.empty[Card])((cards, page) => cards ++ page.filterNot(card => cards.exists(_.slug == card.slug)))

  /** Does another list page follow `pages`: fewer than [[MaxPages]] read, and the last one added a card. */
  def moreCards(pages: Seq[Seq[Card]]): Boolean =
    pages.size < MaxPages && (pages match {
      case earlier :+ last => last.exists(card => !earlier.exists(_.exists(_.slug == card.slug)))
      case _               => false
    })

  val BaseUrl = "https://cinemas.bfi.org.uk"


  def listUrl(page: Int): String = s"$BaseUrl/whats-on/show-list-page.partial?page=$page"
  def filmUrl(slug: String): String = s"$BaseUrl/whats-on/$slug"

  /** How many film pages are read at once. The site takes ~1.2s to render each one (from the
   *  worker and from a Mac alike, 2026-10-19), so at the default two the ~120 of them took
   *  ~75s and every scrape was cut at the 45s adaptive ceiling, leaving the venue on Flicks,
   *  which lists it with no times (2026-10-12..19, every run). Eight brings the whole scrape
   *  to ~30s: the seven list pages, walked in turn, are ~10s of it. */
  val FilmPagesAtOnce = 8

  /** A venue the site sells: the name it gives it on a performance block, and the line naming the screen. */
  enum Site(val venue: String, val screen: Regex) {
    /** The four NFT screens: "NFT1" until 2026-11, "Screen NFT1" since. */
    case Southbank extends Site("BFI Southbank", """(?:Screen\s+)?(NFT\s*\d+)""".r)
    /** The one IMAX screen: "BFI IMAX" on a line of its own until 2026-12, only its venue line "BFI IMAX, Waterloo" since. */
    case Imax extends Site("BFI IMAX, Waterloo", """(BFI IMAX)(?:,\s*Waterloo)?""".r)
  }

  /** A guard on the page walk: the site lists five or six pages. */
  private val MaxPages = 40

  private val ImageProxyHref = """/_image\?(?:[^#]*&)?href=([^&]+)""".r

  private val Slug = """^/whats-on/([a-z0-9][a-z0-9-]*)$""".r

  /** A day heading, "Fri 23 Oct": weekday, day, month. */
  private val DayHeading = """^\s*[A-Za-z]+\s+(\d{1,2})\s+([A-Za-z]+)\s*$""".r

  /** The BBFC badge the card draws as an inline SVG, its `<title>BBFC 15_RGB</title>`
   *  URL-encoded in the `data:` source. */
  private val BbfcBadge = s"""(?i)BBFC(?:%20|\\s)(${BbfcCertificate.alternation(BbfcCertificate.Public :+ BbfcCertificate.Restricted)})_""".r

  final case class Card(slug: String, title: String, synopsis: Option[String], runtime: Option[Int],
                        year: Option[Int], image: Option[String], certificate: Option[String] = None)

  private case class Slot(card: Card, facts: FilmFacts, showtime: Showtime)

  /** One list page's film cards. */
  def parseCards(html: String): Seq[Card] =
    Jsoup.parse(html, BaseUrl).select("article.showCard").asScala.toSeq.flatMap { card =>
      for
        link  <- Option(card.selectFirst("a.card-link[href]"))
        slug  <- Slug.findFirstMatchIn(link.attr("href")).map(_.group(1).nn) // `.nn`: the group is mandatory
        title <- Some(link.text.collapsedSpaces).filter(_.nonEmpty)
      yield Card(
        slug     = slug,
        title    = title,
        synopsis = Option(card.selectFirst(".cardContent p")).map(_.text.trim).filter(_.nonEmpty),
        runtime  = Option(card.selectFirst("time[datetime^=PT]"))
          .flatMap(t => TimeValue.of(Duration.parse(t.attr("datetime")).toMinutes.toInt)).filter(_ > 0),
        year     = Option(card.selectFirst(".workData")).flatMap(yearOf),
        image    = Option(card.selectFirst(".showImage img[src]")).flatMap(ScrapeImages.largestImageUrl).map(original),
        certificate = card.select(".workData img[src^=data:]").asScala.flatMap(i => BbfcBadge.findFirstMatchIn(i.attr("src"))).headOption
          .map(_.group(1).nn.toUpperCase(java.util.Locale.ROOT)) // `.nn`: the group is mandatory
      )
    }

  /** The CMS original behind the site's resizing proxy (`/_image?href=<original>&w=1280…`). */
  private def original(src: String): String =
    ImageProxyHref.findFirstMatchIn(src).flatMap(m => decoded(m.group(1).nn)).getOrElse(src) // `.nn`: the group is mandatory

  /** `text` percent-decoded; `None` for a malformed escape. */
  private def decoded(text: String): Option[String] =
    try Some(URLDecoder.decode(text, UTF_8)) catch { case _: IllegalArgumentException => None }

  /** The year the card's information row gives as a span of its own ("1989"). */
  private def yearOf(row: Element): Option[Int] =
    row.select("span").asScala.map(_.text.trim).collectFirst { case y if y.matches("\\d{4}") => y }
      .flatMap(ScraperParse.yearIn)

  /** A film page's performances at `site` from `today` on: each block in
   *  `section#shows` on the day of the heading nearest before it. */
  def performances(html: String, today: LocalDate, site: Site): Seq[Showtime] = {
    val shows = Jsoup.parse(html, BaseUrl).select("section#shows h3, section#shows div.performanceDetails").asScala.toSeq
    val dated = shows.scanLeft((Option.empty[LocalDate], Option.empty[Element])) {
      case (_, heading) if heading.tagName == "h3" => (dayOf(heading.text, today), None)
      case ((day, _), block)                       => (day, Some(block))
    }
    dated.collect { case (Some(day), Some(block)) if !day.isBefore(today) && block.attr("data-ga-vanue").trim.equalsIgnoreCase(site.venue) => (day, block) }
      .flatMap { case (day, block) =>
        for
          sale   <- Option(block.selectFirst("a, button"))
          time   <- ScrapeClock.parseHHmm(sale.text)
          screen <- block.select("p").asScala.map(_.text.trim).collectFirst { case site.screen(name) => name.nn } // `.nn`: the bound group is mandatory
        yield Showtime(
          dateTime   = day.atTime(time),
          bookingUrl = Some(sale.attr("abs:href")).filter(_.startsWith("http")),
          room       = Some(screen),
          format     = formatsOf(block.attr("data-ga-show-format")))
      }.distinct
  }

  /** The projection formats the block's `data-ga-show-format` ("IMAX (with laser), 3D", "35mm") names, as the other clients
   *  spell them; a restoration note ("4K Restoration") is no format. */
  def formatsOf(attribute: String): List[String] =
    attribute.split(",").iterator.map(_.trim.toLowerCase(java.util.Locale.ROOT)).flatMap(Formats.getOrElse(_, Nil)).toList.distinct

  private val Formats = Map("imax (with laser)" -> List("IMAX"), "imax 70mm" -> List("IMAX", "70MM"), "3d" -> List("3D"), "35mm" -> List("35MM"))

  /** The date a day heading ("Fri 23 Oct") names, placed in the year that keeps it upcoming. */
  private def dayOf(heading: String, today: LocalDate): Option[LocalDate] =
    for
      m        <- DayHeading.findFirstMatchIn(heading)
      month    <- ScrapeDates.englishMonth(m.group(2).nn) // `.nn`: the group is mandatory
      dayMonth <- ScrapeDates.monthDay(m.group(1).nn.toInt, month) // `.nn`: the group is mandatory
      day      <- ScrapeDates.upcomingDate(dayMonth, today)
    yield day

  /** A film page read for a venue: its performances there, and what the page says of the film. */
  final case class FilmPage(showtimes: Seq[Showtime], facts: FilmFacts)

  object FilmPage {
    /** A film page read for every venue the site sells. */
    def ofEach(html: String, today: LocalDate): Map[Site, FilmPage] = {
      val facts = filmFacts(html)
      Site.values.map(site => site -> FilmPage(performances(html, today, site), facts)).toMap
    }
  }

  /** What a film page says of the film, beside its performances: the facts block ("Year", "Director", "Cast", "Country"),
   *  the full description (the card's synopsis is cut short) and the trailer its dialog embeds. The page offers no running time. */
  final case class FilmFacts(director: Seq[String] = Nil, cast: Seq[String] = Nil, countries: Seq[String] = Nil,
                             year: Option[Int] = None, description: Option[String] = None, trailerUrl: Option[String] = None)

  def filmFacts(html: String): FilmFacts = {
    val page  = Jsoup.parse(html, BaseUrl)
    val facts = page.select(".show-details .meta-item").asScala.flatMap { item =>
      for label <- Option(item.selectFirst("h2")); value <- Option(item.selectFirst("span")) yield label.text.trim.toLowerCase(java.util.Locale.ROOT) -> value.text.trim
    }.toMap
    FilmFacts(
      director    = ScraperParse.labelledItems(facts, "director"),
      cast        = ScraperParse.labelledItems(facts, "cast"),
      countries   = ScraperParse.labelledItems(facts, "country"),
      year        = facts.get("year").flatMap(ScraperParse.yearIn),
      description = Some(page.select(".show-details .description .wysiwyg p").asScala.map(_.text.trim).filter(_.nonEmpty).mkString("\n\n")).filter(_.nonEmpty),
      trailerUrl  = Option(page.selectFirst("dialog iframe[data-src]")).flatMap(i => TrailerEmbed.youTubeId(i.attr("data-src"))).map(id => s"https://www.youtube.com/watch?v=$id"))
  }

  /** The cards joined to their film pages (by slug): one [[CinemaMovie]] per film with any performance at the venue. */
  def films(cards: Seq[Card], pages: Map[String, FilmPage], cinema: Cinema): Seq[CinemaMovie] = {
    val slots = for
      card     <- cards
      page     <- pages.get(card.slug).toSeq
      showtime <- page.showtimes
    yield Slot(card, page.facts, showtime)

    SlotsToMovies.fold(slots, _.card.title, _.showtime) { (title, group, showtimes) =>
      val card  = group.first.card
      val facts = group.first.facts
      CinemaMovie(
        movie       = Movie(title, runtimeMinutes = card.runtime, releaseYear = card.year.orElse(facts.year), countries = facts.countries),
        cinema      = cinema,
        posterUrl   = card.image,
        filmUrl     = Some(filmUrl(card.slug)),
        synopsis    = facts.description.orElse(card.synopsis),
        cast        = facts.cast,
        director    = facts.director,
        trailerUrl  = facts.trailerUrl,
        showtimes   = showtimes,
        externalIds = Map("bfi" -> card.slug),
        ageRating   = card.certificate
      )
    }
  }
}
