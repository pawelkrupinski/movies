package services.cinemas.uk

import java.time.LocalDate

import models.*
import org.jsoup.nodes.Element

/**
 * How one Admit One (admit-one.co.uk, the cinema booking platform) venue site lays its programme out. The platform
 * has no JSON feed or API of its own: each venue's site is server-rendered, and ONE page of it carries every day the
 * venue has published (checked 2026-12-03, `docs/design/` none: the sites' own `/` and `/whatson`), so a venue's whole
 * scrape is one request. A layout turns that page into the venue's listing, from `today` (the scrape's one reading of
 * the clock) on.
 */
sealed trait AdmitOneLayout {
  /** The page at `url` as the venue's films with their showtimes from `today` on, within [[services.cinemas.common.ScrapeHorizon]].
   *  A page without its programme shell throws: that is a template change, not an empty programme. */
  def moviesOf(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie]
}

object AdmitOneLayout {
  /** Arc Cinemas' and Movie House's sites (`<town>.arccinema.co.uk`, `moviehouse.co.uk/<town>/whatson`): one panel a day. */
  case object Panels extends AdmitOneLayout {
    def moviesOf(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOnePanelsParser.parse(html, url, cinema, today)
  }

  /** Merlin Cinemas' sites (`<town>.merlincinemas.co.uk`): one "full schedule" card a film, a row a day. */
  case object FullSchedule extends AdmitOneLayout {
    def moviesOf(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
      AdmitOneScheduleParser.parse(html, url, cinema, today)
  }
}

/** One screening a layout read, with the film's card it sits in (the film's facts are read off the first of a film's). */
private[uk] final case class AdmitOneSlot(title: String, card: Element, showtime: Showtime)
