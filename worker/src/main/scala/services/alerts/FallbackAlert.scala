package services.alerts

import java.time.Duration

import models.{Cinema, Opening}
import services.cinemas.common.SourceFallbackScraper
import services.fallback.{FallbackEvent, FallbackState}

/**
 * Turns a fallback transition into the Telegram alert text — but only for the
 * events worth paging: a venue that has been served by the fallback for
 * [[PageAfter]] (its own scraper is down for good, not for a morning), its
 * RECOVERED once such a spell ends, and UNCOVERED (nothing is serving it at all).
 *
 * ENTER IS NOT A PAGE. The fallback is serving the venue's showtimes, so entering it
 * asks nothing of anyone: in the week to 2026-10-19 PL and UK paged ENTER and then
 * RECOVERED four to seven hours later with nobody acting in between. A spell is paged
 * by the re-probe that first finds it [[PageAfter]] old — the scraper re-probes a
 * venue on fallback at least hourly, so one always crosses — and RECOVERED pages
 * only a spell that long, so every page that goes out has its pair. Both are read off
 * the spell's persisted history (its ENTER, and the transition before this one), so a
 * worker restart neither repeats nor loses one. PROBE_FAILED is otherwise routine
 * backoff noise.
 *
 * UNCOVERED is the first page this venue gets, because by definition it never
 * entered fallback. `SourceFallbackScraper` fires it once per failing spell, so there
 * is no flood to suppress here — except for a seasonal venue ([[Opening.Seasonal]]) off
 * its season, which nothing serving it is exactly what its winter looks like. A spell
 * suppressed that way is fired once more on its first in-season tick, and pages then.
 *
 * A PEER LISTING's empty spell is not a page either ([[peerMessageFor]]: a German venue
 * whose primary is one aggregator and whose fallback chain the others). Filmstarts listing no
 * day for a small venue Cineamo or kinoheld list is a gap between listings the fallback is
 * covering, with nothing for anyone to fix: 30 such spells paged in the 30 days to 2026-11-18,
 * each a day-long page and, mostly, its recovery. Such a spell pages only when the transition
 * past [[PageAfter]] is a real failure (an aggregator page answering 404 is a retired id to
 * re-point) -- the first such pages -- and its RECOVERED pages only when one did.
 */
object FallbackAlert {
  /** How long a venue rides its fallback before that is worth a person's look. */
  val PageAfter: Duration = Duration.ofHours(24)

  /** Whose listing a venue's primary reads: its own site, or an aggregator as its fallback is. */
  enum Primary derives CanEqual { case OwnSite, PeerListing }

  /** The page `event` is worth at a venue whose primary reads its own site. */
  def messageFor(state: FallbackState, event: FallbackEvent, opening: Opening): Option[String] = messageFor(state, event, opening, Primary.OwnSite)
  /** [[messageFor]] at a venue whose primary is a peer listing: its empty spell is not a page. */
  def peerMessageFor(state: FallbackState, event: FallbackEvent, opening: Opening): Option[String] = messageFor(state, event, opening, Primary.PeerListing)

  /** The page `event` is worth for the venue `state` names: its season is the roster's, its primary's reading says whether
   *  its empty spells page ([[Primary.OwnSite]]) or not ([[Primary.PeerListing]]). */
  def pageFor(state: FallbackState, event: FallbackEvent, primary: Primary): Option[String] = {
    val opening = Cinema.byDisplayName.get(state.cinema).fold[Opening](Opening.YearRound)(_.opening)
    messageFor(state, event, opening, primary)
  }

  private def messageFor(state: FallbackState, event: FallbackEvent, opening: Opening, primary: Primary): Option[String] = {
    val spell = Spell.of(state, event, primary)
    event.event match {
      case FallbackEvent.ProbeFailed if spell.paging(event) && !spell.paged =>
        Some(s"⚠️ ${state.cinema} — serving via ${state.fallbackSource} fallback for ${spell.onFallback(event).toHours}h\nReason: ${event.reason}")
      case FallbackEvent.Recovered if spell.onFallback(event).compareTo(PageAfter) >= 0 && (primary == Primary.OwnSite || spell.paged) =>
        Some(s"✅ ${state.cinema} — recovered, own scraper is back")
      // Worth a louder marker than a long fallback: there the listing is still being served,
      // just from a sparser feed. Here it is not being served at all, and the usual
      // cause is that the venue stopped existing upstream — which only a person can
      // confirm and act on, by retiring it from the roster.
      case FallbackEvent.Uncovered if !opening.offSeasonAt(event.at) =>
        Some(s"🚨 ${state.cinema} — down ${downFor(state, event)} and ${state.fallbackSource} has nothing " +
             s"to serve either, so nothing is covering it.\nReason: ${event.reason}\n" +
             "That is what a closed venue (or a retired upstream id) looks like — check whether it still exists.")
      case _ =>
        None
    }
  }

  /** The `kind` a page counts under: the day-long spell's page is the spell's ENTER page, sent late. */
  def kindOf(event: FallbackEvent): TelegramAlertKind =
    TelegramAlertKind.fallback(if event.event == FallbackEvent.ProbeFailed then FallbackEvent.Enter else event.event)

  /** The fallback spell `event` is a transition of: when it entered fallback, and its transitions before `event`. */
  private final case class Spell(entered: Option[java.time.Instant], earlier: Seq[FallbackEvent], primary: Primary) {
    def onFallback(event: FallbackEvent): Duration = entered.map(Duration.between(_, event.at)).getOrElse(Duration.ZERO)

    /** A transition worth the spell's page: one a day or more into it, and -- at a peer listing -- a real failure. */
    def paging(transition: FallbackEvent): Boolean =
      entered.exists(since => !transition.at.isBefore(since.plus(PageAfter))) &&
        !(primary == Primary.PeerListing && transition.reason == SourceFallbackScraper.EmptyReason)

    /** Did one of this spell's transitions before this one (earlier spells' are older than its ENTER) page? */
    def paged: Boolean = earlier.exists(transition => entered.exists(since => !transition.at.isBefore(since)) && paging(transition))
  }

  private object Spell {
    /** The spell's history before `event` (which the scraper prepends), and when it entered fallback: `since` while
     *  it is on it; once RECOVERED clears that, its ENTER -- or, when the 50 kept transitions have pushed that out,
     *  the oldest one kept, which is no earlier than it. */
    def of(state: FallbackState, event: FallbackEvent, primary: Primary): Spell = {
      val earlier = if state.history.headOption.contains(event) then state.history.drop(1) else state.history
      val entered = state.since.orElse(earlier.find(_.event == FallbackEvent.Enter).orElse(earlier.lastOption).map(_.at))
      Spell(entered, earlier, primary)
    }
  }

  /** How long the primary has been down, for the page. Whole hours: the grace window
   *  is 6h, so minutes carry no information a reader would act on. */
  private def downFor(state: FallbackState, event: FallbackEvent): String =
    state.failingSince
      .map(since => s"${Duration.between(since, event.at).toHours}h")
      .getOrElse("the grace window")
}
