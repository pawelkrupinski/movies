package services.cinemas.uk

import java.nio.charset.{Charset, StandardCharsets}
import java.time.LocalDate


import models.*
import org.jsoup.nodes.Element
import services.cinemas.common.SlotsToMovies

/**
 * How one Admit One (admit-one.co.uk, the cinema booking platform) venue site lays its programme out. The platform
 * has no JSON feed or API of its own: each venue's site is server-rendered, and ONE page of it carries every day the
 * venue has published (checked 2026-12-03, `docs/design/` none: the sites' own `/` and `/whatson`), so a venue's whole
 * scrape is one request. A layout turns that page into the venue's listing, from `today` (the scrape's one reading of
 * the clock) on.
 */
sealed trait AdmitOneLayout {
  /** The venue's films with their showtimes from `today` on, within [[services.cinemas.common.ScrapeHorizon]], read from
   *  the page at `url` (and, for a layout whose programme spreads over pages, those it names: `read` fetches one).
   *  A page without its programme shell throws: that is a template change, not an empty programme. */
  def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie]

  /** The charset the venue's pages are encoded in (they say UTF-8 but for Reel's, which ship windows-1252 bytes). */
  def charset: Charset = StandardCharsets.UTF_8

  /** Whether the film links this layout reads are event pages of the shape [[AdmitOneEventPage]] reads: the platform's
   *  newer sites'. Merlin's layout has no link, and the Mallard's older markup its own details page. */
  def eventPages: Boolean = true
}

object AdmitOneLayout {
  /** Arc Cinemas' and Movie House's sites (`<town>.arccinema.co.uk`, `moviehouse.co.uk/<town>/whatson`): one panel a day. */
  case object Panels extends AdmitOneLayout {
    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOnePanelsParser.parse(read(url), url, cinema, today)
  }

  /** Orion Cinemas' sites (Dereham, Burgess Hill): the same panels a day, but the pages are windows-1252 bytes ("André Rieu"). */
  case object Windows1252Panels extends AdmitOneLayout {
    override def charset: Charset = Charset.forName("windows-1252")

    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      Panels.moviesOf(read, url, cinema, today)
  }

  /**
   * Reel Cinemas' Admit One sites (`<town>.reelcinemas.co.uk/<town>/whatson`): the same panels, but the what's-on page
   * runs a rolling window (to 2026-12-31, from 2026-12-03) while the venue sells event cinema (RBO, NT Live, André
   * Rieu) months beyond it, so three pages make the programme: the window, the `advancebookings` page (a card per film
   * on sale ahead, its first three screenings) and, for each card that says "Show More", the film's event page.
   */
  case object WithAdvance extends AdmitOneLayout {
    /** The pages' bytes are windows-1252 ("André Rieu", a curly apostrophe) under a UTF-8 meta tag and an ISO-8859-1 header. */
    override def charset: Charset = Charset.forName("windows-1252")

    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
      val advanceUrl = url.stripSuffix("whatson") + "advancebookings"
      val window     = AdmitOnePanelsParser.parse(read(url), url, cinema, today)
      val cards      = AdmitOneAdvanceParser.parse(read(advanceUrl), advanceUrl, cinema, today)
      val events     = cards.flatMap(card => card.moreAt.map(at => card.film.copy(showtimes = AdmitOnePanelsParser.eventShowtimes(read(at), at, today))))
      SlotsToMovies.mergeMovies(window ++ cards.map(_.film) ++ events, film => film.filmUrl.getOrElse(film.movie.title))
    }
  }

  /**
   * The Admit One sites whose home page prints only the next few days (Dome Worthing, Forest Walthamstow, Genesis, The Island, Lockworks, Majestic King's Lynn,
   * Royal Sutton Coldfield, Wellington Orbit): their `/whatson/all` page is a card per film with every day it plays, the whole programme in one request.
   * The pages are windows-1252 bytes under a UTF-8 meta tag.
   */
  case object AllFilms extends AdmitOneLayout {
    override def charset: Charset = Charset.forName("windows-1252")

    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOneAllFilmsParser.parse(read(url), url, cinema, today)
  }

  /**
   * The Mallard Guernsey's site, on the platform's older markup: `/whatson/all` is one block a film with a table of every day it plays
   * (to 2027-01-07, the latest of its event pages' days, checked 2026-12-04), one request for the whole programme. windows-1252 bytes.
   */
  case object TimesTable extends AdmitOneLayout {
    override def eventPages: Boolean = false
    override def charset: Charset = Charset.forName("windows-1252")

    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOneTimesParser.parse(read(url), url, cinema, today)
  }

  /** Merlin Cinemas' sites (`<town>.merlincinemas.co.uk`): one "full schedule" card a film, a row a day. */
  case object FullSchedule extends AdmitOneLayout {
    override def eventPages: Boolean = false
    def moviesOf(read: String => String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOneScheduleParser.parse(read(url), url, cinema, today)
  }
}

/** One screening a layout read, with the film's card it sits in (the film's facts are read off the first of a film's). */
private[uk] final case class AdmitOneSlot(title: String, card: Element, showtime: Showtime)

private[uk] object AdmitOneSlot {
  private val Runtime = """Run(?:ning)? [Tt]ime:\s*(\d+)""".r

  /** The film's running time, as the card prints it ("Running time: 117 mins", "Run Time: 165 mins."). */
  def runtimeMinutes(card: Element): Option[Int] =
    Runtime.findFirstMatchIn(card.text).flatMap(m => m.group(1).nn.toIntOption).filter(_ > 0) // `.nn`: the group is mandatory

  /** What a layout found in a film's card: the `poster` and `link` elements, and the age rating as it read it. */
  final case class Found(poster: Option[Element], link: Option[Element], ageRating: Option[String])

  /** The films of `slots`, each film's facts read off the first of its slots' card by the layout's `found`. */
  def films(slots: Seq[AdmitOneSlot], cinema: Cinema)(found: Element => Found): Seq[CinemaMovie] =
    SlotsToMovies.foldBlocks(slots, _.title, slot => Seq(slot.showtime))((title, group, showtimes) =>
      group.headOption.map(first => film(title, first.card, showtimes, cinema, found(first.card))))

  /** The film of a card: its poster and page from the elements the layout `found`, its age rating as it read it. */
  def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema, found: Found): CinemaMovie = {
    val Found(poster, link, ageRating) = found
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = runtimeMinutes(card)),
      cinema    = cinema,
      posterUrl = poster.map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = link.map(_.attr("abs:href")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = ageRating)
  }
}
