package tools

import java.time.{Clock, Instant, LocalDate, ZoneOffset}

/** A clock for specs whose code under test needs one but whose assertions don't depend on which
 *  instant it reads — only that it never moves with the wall clock, so no spec's verdict depends
 *  on the time of day it runs (the read-model projector's content check picks its slice by it). */
object SpecClock {
  val Pinned: Clock = Clock.fixed(Instant.parse("2026-09-07T00:00:00Z"), ZoneOffset.UTC)

  /** [[Pinned]]'s instant — the `at` a spec hands a write whose row stamp it does not care about. */
  val PinnedInstant: Instant = Pinned.instant()

  /** [[Pinned]]'s day — the `today` a scraper spec hands a client whose parse does not depend on it. */
  val PinnedDay: LocalDate = LocalDate.ofInstant(Pinned.instant(), ZoneOffset.UTC)

  /** The latest year a title may name, read off [[Pinned]] — what a spec's title readers and record accessors cap a
   *  year by. `import tools.SpecClock.given`. */
  given latestTitleYear: services.evidence.LatestTitleYear = services.evidence.LatestTitleYear.of(Pinned)
}
