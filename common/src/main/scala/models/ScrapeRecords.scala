package models

import tools.LibraryEquality.given

import java.time.Instant

/** What a scrape attempt amounted to. Mirrors how the uptime view reads a
 *  cinema: it produced a listing, it came back blank, or it blew up. */
sealed abstract class ScrapeOutcome(val label: String) derives CanEqual

object ScrapeOutcome {
  /** The client returned films. The only outcome that carries content. */
  case object Ok extends ScrapeOutcome("ok")

  /** The client returned successfully with ZERO films — the "white" scrape. Nearly
   *  always a silent failure (a changed layout, a blocked page that still renders),
   *  occasionally a cinema that genuinely has nothing on. */
  case object Empty extends ScrapeOutcome("empty")

  /** The scrape threw — the "red" scrape. */
  case object Failed extends ScrapeOutcome("failed")

  val all: Seq[ScrapeOutcome]              = Seq(Ok, Empty, Failed)
  def byLabel(l: String): Option[ScrapeOutcome] = all.find(_.label == l)
}

/** A scrape that produced films, kept verbatim as the client emitted it. */
case class SuccessfulScrape(
  at:              Instant,
  // Did the client see the cinema's WHOLE listing? A chunked scrape that lost a
  // chunk records `false` — a replay must not treat such a row as the cinema's
  // full repertoire.
  listingComplete: Boolean,
  films:           Seq[CinemaMovie]
) {
  def showtimeCount: Int = films.iterator.map(_.showtimes.size).sum
}

/** A venue's last successful listing without its showtimes: each film with none of them, beside the digest of the
 *  ones it has (`showtimes.##`) — enough to tell they moved, nothing to build a screening from. A film the reader's
 *  `keepsDays` keeps — the identity intake's: one billing a stage work — keeps the DAYS it screens on, one bare showtime
 *  each ([[LeanListing.leanFilm]]): what places a relay in its season and on its broadcast day
 *  (`services.identity.Listing.broadcastSeason`, `agreement.Broadcast`). Every other film keeps the SEASON it screens in
 *  ([[LeanListing.seasonOnly]]), which the identity rules read of every listing (`MeasuredListing.screeningsSeason`). */
final case class LeanListing(cinema: Cinema, at: Instant, films: Seq[(CinemaMovie, Int)])

object LeanListing {
  def of(row: ArchivedScrape, keepsDays: CinemaMovie => Boolean): Option[LeanListing] =
    row.lastSuccess.map(s => LeanListing(row.cinema, s.at, s.films.map(f => leanFilm(f, keepsDays) -> f.showtimes.##)))

  /** `film` as a lean read gives it: one showtime per day it screens on, where `keepsDays` keeps it, else the season
   *  of the first ([[seasonOnly]]). A film read lean already reads the same again, so whoever holds one need not ask how
   *  it was read (`services.identity.ModelRead`); one whose days were [[unread]] stays unread. */
  def leanFilm(film: CinemaMovie, keepsDays: CinemaMovie => Boolean): CinemaMovie = {
    val screened = film.showtimes.map(_.dateTime.toLocalDate)
    if screened.contains(UnreadDay) then film
    else film.copy(showtimes =
      if keepsDays(film) then days(screened) else screened.filter(_ != SeasonOnlyDay).minOption.fold(Seq.empty[models.Showtime])(seasonOnly))
  }

  /** `keepsDays` remembered by title for one read: a country's films repeat few titles (US 2026-10-06: 98,638 films,
   *  2,181 titles), and read for each film a whole lean read allocated 584 MB. Held by its read alone. */
  final class ByTitle(keepsDays: CinemaMovie => Boolean) {
    private val known = new java.util.HashMap[(String, Option[String]), java.lang.Boolean]()
    def apply(film: CinemaMovie): Boolean =
      known.computeIfAbsent((film.movie.title, film.movie.rawTitle), _ => java.lang.Boolean.valueOf(keepsDays(film))).booleanValue
  }

  /** The day standing for "not read" where days travel as showtimes: no venue screens in year 1. */
  val UnreadDay: java.time.LocalDate = java.time.LocalDate.of(1, 1, 1)

  /** A kept film's days a lean read could not read: one showtime on [[UnreadDay]], which its listing reads as days
   *  unknown (`services.identity.vocabulary.ScreeningDays.Unknown`) — never as none. */
  val unread: Seq[models.Showtime] = Seq(models.Showtime(UnreadDay.atStartOfDay, None))

  /** The day marking a lean film's other showtime as standing for the season it screens in alone ([[seasonOnly]]): no
   *  venue screens in year 2. */
  val SeasonOnlyDay: java.time.LocalDate = java.time.LocalDate.of(2, 1, 1)

  /** A lean film's showtimes when its days are not kept: its first day and [[SeasonOnlyDay]] — which its listing reads
   *  as the season that day falls in and no screening day (`services.identity.vocabulary.ScreeningDays.ofSeason`). A rule reading
   *  the season (a festival's catalogue namesake, a namesake only streamed in the venue's country) reads it in prod's
   *  lean take-up as in a whole read; with no day at all it never fired there (DE "The Killer", 2026-10-21). */
  def seasonOnly(first: java.time.LocalDate): Seq[models.Showtime] =
    Seq(models.Showtime(SeasonOnlyDay.atStartOfDay, None), models.Showtime(first.atStartOfDay, None))

  /** One bare showtime (no URL, room or format) at the start of each of `screened`'s days, in order. */
  def days(screened: Iterable[java.time.LocalDate]): Seq[models.Showtime] =
    screened.toSeq.distinct.sorted.map(day => models.Showtime(day.atStartOfDay, None))
}

/** A scrape attempt that produced nothing — empty or thrown. Carries no content
 *  by definition, so it is recorded as a marker beside the last good listing
 *  rather than in place of it. */
case class BarrenAttempt(
  at:      Instant,
  outcome: ScrapeOutcome,
  // The exception's message for a [[ScrapeOutcome.Failed]]; `None` for an empty.
  error:   Option[String],
  // When the CURRENT unbroken run of barren attempts began — carried forward from
  // the marker this one replaces, and reset by any success (which clears the
  // marker outright). `None` on a row written before this field existed, which
  // reads as "as far as we know, since `at`".
  //
  // The last attempt alone cannot tell a blip from a cinema that is GONE, and
  // that difference decides whether a red row is worth acting on: an aggregator
  // venue page that 404s forever (flicks.us and filmstarts.de both list venues
  // whose pages are dead) looks exactly like one that 404'd once. See
  // [[GoneUpstream]].
  since:   Option[Instant] = None,
  // How many separate scrape runs in a row, ending with this one, have FAILED — 0
  // for an empty. Retries of one run are one run ([[SeparateRuns]]). `None` for a run that began before the count existed, which stays
  // uncounted until it ends (see [[BarrenAttempt.continuing]]).
  failedRuns: Option[Int] = None,
  // NoScheduleListed when the source itself affirmatively listed NO schedule — the venue's page parsed and said it
  // has nothing on (a drive-in closed for the season), rather than an empty result nothing vouches for
  // (Unvouched). Only ever NoScheduleListed on an [[ScrapeOutcome.Empty]]: a throw vouches for nothing. Not carried
  // forward by [[BarrenAttempt.continuing]] — each attempt answers for itself, so a later failure
  // or an unvouched empty clears it. See [[ScrapeAttempt.emptyListing]].
  emptyListing: EmptyListing = EmptyListing.Unvouched,
  // The upstream listing that produced this attempt (`CinemaScraper.sourceKey`) — what a 404 is a
  // verdict ON. A venue re-wired to another source has not been heard from at its new one, so the
  // gone-page back-off ([[GoneUpstream.skipScrape]]) holds only while the venue's scraper still
  // reads this source. `None` on a row written before the field existed: an unknown source, which
  // never parks a venue — one probe re-records it with its source.
  sourceKey: Option[String] = None
) {
  /** When this barren run started — `since` once one has been carried, else this
   *  attempt itself. */
  def runStartedAt: Instant = since.getOrElse(at)
  /** Did the source affirmatively list no schedule ([[EmptyListing.NoScheduleListed]])? */
  def noScheduleListed: Boolean = emptyListing == EmptyListing.NoScheduleListed
}

object BarrenAttempt {
  /** `attempt`, stamped with the run it CONTINUES: the existing marker's start
   *  when there is one, otherwise its own. Pure, and called by every
   *  implementation at the point where it already holds the row it is replacing —
   *  a real store and a fake must not disagree about when a run began. */
  def continuing(existing: Option[BarrenAttempt], attempt: BarrenAttempt): BarrenAttempt = {
    // A different known source is a different page: its run starts over, so a re-sourced venue is
    // not parked on its old source's age. An unrecorded source (a row from before the field) can't
    // be told apart and continues — resetting would restart every long-dead venue's streak at once.
    val sameRun = existing.filterNot(previous => previous.sourceKey.isDefined && previous.sourceKey != attempt.sourceKey)
    attempt.copy(
      since      = Some(sameRun.map(_.runStartedAt).getOrElse(attempt.at)),
      failedRuns = failedRunsAfter(sameRun, attempt))
  }

  /** A failure in a new run ([[SeparateRuns]]) extends the previous failure's count,
   *  a retry of the same run leaves it; anything else ends the streak. An uncounted
   *  previous failure (written before the count existed) keeps the streak uncounted:
   *  restarting it at one would page, a few runs after this shipped, for every
   *  long-dead venue already in the archive. */
  private def failedRunsAfter(existing: Option[BarrenAttempt], attempt: BarrenAttempt): Option[Int] =
    if attempt.outcome != ScrapeOutcome.Failed then Some(0)
    else existing.filter(_.outcome == ScrapeOutcome.Failed).fold(Some(1)) { previous =>
      if SeparateRuns.isNewRun(previous.at, attempt.at) then previous.failedRuns.map(_ + 1) else previous.failedRuns
    }
}

/**
 * One cinema's archive row: its last scrape that had content, plus — when the
 * cinema has since come back blank or thrown — the newest such attempt.
 *
 * The content is the consolidated `Seq[CinemaMovie]` a client produced, after a
 * chunked scraper's chunks have been reduced and before `MovieCache` folds it
 * into the corpus. Parsed domain output, not the raw HTML/JSON behind it, so a
 * scrape can be replayed — into a test, into an empty database, into a local
 * stack — without going back to the network.
 */
case class ArchivedScrape(
  cinema:      Cinema,
  // The city this cinema is listed under (`Cinema.cityOf`), carried so a replay
  // can group by city without re-deriving it. `None` for a synthetic
  // chain-detail source belonging to no single city.
  city:        Option[String],
  // The last scrape with films in it. `None` only for a cinema that has never
  // produced any since the archive began.
  lastSuccess: Option[SuccessfulScrape],
  // The newest attempt that produced nothing, kept only while it is NEWER than
  // [[lastSuccess]] — so the pair reads as "here is the listing, and here is
  // what has happened since". Cleared the moment a scrape succeeds again.
  lastBarren:  Option[BarrenAttempt]
) {
  def films: Seq[CinemaMovie] = lastSuccess.map(_.films).getOrElse(Seq.empty)

  /** How this cinema's most recent attempt ended. */
  def outcome: ScrapeOutcome = lastBarren.map(_.outcome).getOrElse(ScrapeOutcome.Ok)

  /** When we last saw a real listing from this cinema. */
  def contentAt: Option[Instant] = lastSuccess.map(_.at)

  /** Is the stored listing still what the cinema last actually served? False once
   *  a blank or failing scrape has landed on top of it. */
  def current: Boolean = lastBarren.isEmpty
}

/** One cinema's row as the content census reads it: when it last produced films
 *  (`None`: never), and whether the newest attempt since then was its source
 *  affirmatively listing no schedule — a venue closed for the season, as opposed to
 *  one whose parser may have stopped matching. */
final case class ContentStamp(lastContentAt: Option[Instant], emptyListing: EmptyListing = EmptyListing.Unvouched) {
  /** Did the newest attempt since its content affirmatively list no schedule ([[EmptyListing.NoScheduleListed]])? */
  def noScheduleListed: Boolean = emptyListing == EmptyListing.NoScheduleListed
}

object ContentStamp {
  def of(row: ArchivedScrape): ContentStamp =
    ContentStamp(row.contentAt, row.lastBarren.fold(EmptyListing.Unvouched)(_.emptyListing))
}

/** One scrape attempt as the runner observed it — the archive's input. Its
 *  [[outcome]] is derived, not passed, so "empty means barren" is decided in one
 *  place rather than at each call site. */
case class ScrapeAttempt(
  cinema:          Cinema,
  city:            Option[String],
  at:              Instant,
  listingComplete: Boolean,
  films:           Seq[CinemaMovie],
  error:           Option[String] = None,
  // What the scraper's source said of an empty listing (`CinemaScraper.emptyListing`): NoScheduleListed when it
  // affirmatively has no schedule. Read only when the attempt is EMPTY.
  emptyListing:    EmptyListing = EmptyListing.Unvouched,
  // The scraper's `CinemaScraper.sourceKey`, kept on a barren marker ([[BarrenAttempt.sourceKey]]).
  sourceKey:       Option[String] = None
) {
  def outcome: ScrapeOutcome =
    if error.isDefined then ScrapeOutcome.Failed
    else if films.isEmpty then ScrapeOutcome.Empty
    else ScrapeOutcome.Ok

  /** What the archive files this attempt as: a listing replaced (it has content), or a barren marker beside the old one. */
  def filing: Either[SuccessfulScrape, BarrenAttempt] = outcome match {
    case ScrapeOutcome.Ok => Left(SuccessfulScrape(at, listingComplete, films))
    case barren           => Right(BarrenAttempt(at, barren, error,
      emptyListing = if barren == ScrapeOutcome.Empty then emptyListing else EmptyListing.Unvouched, sourceKey = sourceKey))
  }
}

