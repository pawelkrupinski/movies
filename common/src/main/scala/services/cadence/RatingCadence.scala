package services.cadence

import java.time.{Duration as JDuration, Instant, LocalDate}
import java.time.temporal.ChronoUnit

import scala.concurrent.duration.*

import models.{RatingChange, RatingChangeStats}

object RatingCadence {
  /** Fastest cadence — a fresh or just-changed film is rechecked this often. */
  val BaseInterval: FiniteDuration = 2.hours

  /** Slowest cadence — a film whose value hasn't visibly moved in many refreshes
   *  is rechecked no less often than this. */
  val MaxInterval: FiniteDuration = 4.days

  /** Rolling window over which we keep change/check counts ("last week of data"). */
  val Window: FiniteDuration = 7.days

  /** Consecutive no-change refreshes required to lengthen the cadence by one step
   *  (one doubling). Backing off is conservative: we want several quiet checks in a
   *  row before trusting the value enough to wait longer. Tightening is the opposite
   *  — a single visible change drops the cadence one step (see [[record]]). */
  val StepUpAfter: Int = 3

  /** Highest backoff exponent worth holding: the smallest level whose interval
   *  already reaches [[MaxInterval]]. Climbing past it would only re-clamp to the
   *  cap, but it would also make the progressive tighten take more changes to
   *  recover, so we stop the level here (base 2h, cap 4d ⇒ level 6). */
  private[cadence] val MaxLevel: Int =
    Iterator.from(0).find(l => BaseInterval.toMillis * (1L << l) >= MaxInterval.toMillis).getOrElse(20)

  /** Fold one refresh outcome into the stats. `reportedValue` is `Some(displayValue)`
   *  when this refresh (re)set the row's displayed badge text, or `None` for a
   *  no-change / failed refresh.
   *
   *  A reported value counts as a CHANGE only when it differs from the last
   *  recorded displayed value. The per-row refresh reports `Some(value)` whenever
   *  it writes the row's rating field — including when a re-keyed / re-resolved row
   *  goes `None → 7.3` and lands on the SAME value the user already saw (e.g. a
   *  title-rule fold re-keys the cache row while the cadence stays tmdbId-keyed).
   *  That isn't a visible change, so we dedup against `lastChange.to`; otherwise
   *  every re-resolution would log a phantom "7.3 → 7.3" change and pin the film to
   *  the base interval forever.
   *
   *  The backoff LEVEL drives the interval: it climbs one step only after
   *  [[StepUpAfter]] consecutive no-change refreshes (conservative lengthening) and
   *  drops one step on each visible change (progressive tightening, floored at 0).
   *  The `unchangedStreak` counts the consecutive no-change refreshes feeding that
   *  step-up and resets on a change; the window counters roll over once the window
   *  is older than [[Window]] so the volatility view tracks ~the last week; a real
   *  change shifts `lastChange` → `prevChange` and records the new one. */
  def record(prev: Option[RatingChangeStats], reportedValue: Option[String], now: Instant): RatingChangeStats = {
    val live       = prev.filter(s => withinWindow(s.windowStartedAt, now))
    val priorValue = prev.flatMap(_.lastChange).map(_.to)
    val changed    = reportedValue.exists(v => !priorValue.contains(v))
    val priorLevel = live.map(_.backoffLevel).getOrElse(0)
    val streak     = if (changed) 0 else live.map(_.unchangedStreak).getOrElse(0) + 1
    val level      =
      if (changed)                        math.max(0, priorLevel - 1)         // progressive tighten: one step per change
      else if (streak % StepUpAfter == 0) math.min(MaxLevel, priorLevel + 1)  // conservative lengthen: one step per StepUpAfter quiet checks
      else                                priorLevel
    val checks     = live.map(_.windowChecks).getOrElse(0) + 1
    val changes    = live.map(_.windowChanges).getOrElse(0) + (if (changed) 1 else 0)
    val anchor     = live.map(_.windowStartedAt).getOrElse(now)
    // Change history carries from `prev` (NOT `live`) so it survives the window
    // roll — it's the last two changes ever, not last-week.
    val (lastCh, prevCh) =
      if (changed) (reportedValue.map(v => RatingChange(now, priorValue.getOrElse(""), v)), prev.flatMap(_.lastChange))
      else         (prev.flatMap(_.lastChange), prev.flatMap(_.prevChange))
    RatingChangeStats(streak, checks, changes, anchor, now, lastCh, prevCh, level)
  }

  /** Interval before this film's next refresh of this source. Never-seen (None)
   *  starts at the base; otherwise base doubled per backoff level, capped. */
  def intervalFor(stats: Option[RatingChangeStats]): FiniteDuration =
    stats.map(s => intervalForLevel(s.backoffLevel)).getOrElse(BaseInterval)

  /** The slowest any source of a film is rechecked from [[PremiereLeadDays]] before its release through
   *  [[PremiereTailDays]] after it ([[premiereCap]]): the weeks its scores move most. Critics' reviews arrive when the
   *  review embargo lifts, days to about two weeks before release, and the Tomatometer and Metascore swing with every
   *  batch until the opening weekend's reviews are in; audiences' IMDb and Filmweb votes pile in over the opening week.
   *  Left to the adaptive backoff, a film quiet before its release had climbed to 4 days by its premiere, and a first
   *  score dropped it one level only: "Avengers: Doomsday"'s RT (rt|tmdb:1003596) went 4 days -> 64h on its first
   *  score, 51% on its 2026-12-16 release day, and kept that while RT fell to 44% over the next day (the owner,
   *  2026-12-17). 4h is backoff level 1; a film whose value moves still tightens below it to the base. */
  val PremiereInterval: FiniteDuration = 4.hours

  /** The slowest a film is rechecked in the weeks after its opening week, up to [[SettlingTailDays]] after release:
   *  late reviews still trickle in, so the cadence decays in a step before the film's own backoff takes over. */
  val SettlingInterval: FiniteDuration = 12.hours

  /** Days before its release that a film's sources are held to [[PremiereInterval]]: the review embargo of a wide
   *  release lifts up to about two weeks ahead. On the prod mirror (2026-12-17) the first RT and Metacritic scores of
   *  2026-08..12 releases were seen 1-15 days before their TMDB release date (Animol -1.4, Barbara Forever -4.6,
   *  100 Sunset -13.1, Making Marie Antoinette -14.6), "Avengers: Doomsday"'s on its release day; scores first seen
   *  3-5 weeks ahead are festival screenings, whose reviews trickle in over months, not in a burst. */
  val PremiereLeadDays: Int = 14

  /** Days after its release a film stays at [[PremiereInterval]] (its opening week), then at [[SettlingInterval]]
   *  until [[SettlingTailDays]]. */
  val PremiereTailDays: Int = 7
  val SettlingTailDays: Int = 21

  /** The longest any source of a film released (or releasing) on `release` waits on `today`: [[PremiereInterval]] from
   *  [[PremiereLeadDays]] before the release through [[PremiereTailDays]] after it, [[SettlingInterval]] until
   *  [[SettlingTailDays]], and no cap outside (the film's own backoff), all inclusive. */
  def premiereCap(release: LocalDate, today: LocalDate): Option[FiniteDuration] = {
    val days = ChronoUnit.DAYS.between(release, today)
    if (days < -PremiereLeadDays || days > SettlingTailDays) None
    else if (days <= PremiereTailDays) Some(PremiereInterval)
    else Some(SettlingInterval)
  }

  /** [[intervalFor]], capped at `cap` ([[premiereCap]]) when the film is near its release. A film already faster keeps
   *  its own interval; outside the window the normal backoff holds. */
  def intervalNearPremiere(stats: Option[RatingChangeStats], cap: Option[FiniteDuration]): FiniteDuration =
    cap.fold(intervalFor(stats))(intervalFor(stats).min(_))

  /** True when this film is on the fastest (base ~2h) cadence — backoff level 0,
   *  or never seen. The rating confirmation deadband only engages here: the
   *  A→B→A rounding-boundary flap concentrates at the base interval (each flip
   *  re-tightens the cadence), while a film that has backed off is stable and a
   *  genuine change on it shouldn't be held for the multi-day interval. */
  def atBaseInterval(stats: Option[RatingChangeStats]): Boolean =
    intervalFor(stats) <= BaseInterval

  /** base × 2^level, clamped to [base, max]. The shift is bounded before it can
   *  overflow a Long; the clamp to `MaxInterval` makes anything past [[MaxLevel]]
   *  a no-op. */
  private[cadence] def intervalForLevel(level: Int): FiniteDuration = {
    val shift  = math.min(math.max(level, 0), 20)
    val millis = math.min(BaseInterval.toMillis * (1L << shift), MaxInterval.toMillis)
    FiniteDuration(millis, MILLISECONDS)
  }

  private def withinWindow(windowStart: Instant, now: Instant): Boolean =
    JDuration.between(windowStart, now).toMillis <= Window.toMillis
}
