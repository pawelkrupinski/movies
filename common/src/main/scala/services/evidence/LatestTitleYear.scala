package services.evidence

import java.time.{Clock, Instant, LocalDate, ZoneOffset}

/** The latest release year a title may name: next year, in UTC. A plausibility cap on a year read out of a title
 *  (`EmbeddedYear`, `SequelMarker`) — only New Year moves it, never a venue's day — so it reads no venue's zone. Its own
 *  file, not `models.VenueClock`: the identity rules version digests everything the title readers reach, and VenueClock
 *  changes for venue timezone fixes no identity decision reads.
 *
 *  A VALUE, read ONCE per unit of work (CLAUDE.md, "Read once"): a request, a resolve, a tick or a task reads it off its
 *  clock at its start ([[LatestTitleYear.of]]) and hands it down, so one unit of work straddling New Year caps by one
 *  year throughout; the next unit reads afresh. The title readers are pure and take the year itself
 *  (`latestYear: Int`). The model accessors that reach them through a venue's representative slot
 *  (`MovieRecord.cinemaData`) take it as a context parameter, so their many readers name no year. */
final case class LatestTitleYear(value: Int) extends CinemaSlotReadings derives CanEqual

object LatestTitleYear {
  /** The year `clock` says now: the one read a unit of work makes. */
  def of(clock: Clock): LatestTitleYear = at(clock.instant())

  /** The year at `now`, for a unit of work that read the instant once already and derives the rest from it. */
  def at(now: Instant): LatestTitleYear = LatestTitleYear(LocalDate.ofInstant(now, ZoneOffset.UTC).getYear + 1)

  /** The year of the context's [[LatestTitleYear]], for a pure title reader's `latestYear`. */
  def current(using latestYear: LatestTitleYear): Int = latestYear.value
}
