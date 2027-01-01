package services.fallback

import java.time.Instant

/**
 * One transition in a cinema's fallback history, newest-first in
 * `FallbackState.history`. Persisted so the /uptime page's fallback section can
 * show not just the current state but how it got there.
 */
case class FallbackEvent(at: Instant, event: String, reason: String)

object FallbackEvent {
  /** Primary first failed/emptied and the fallback source took over. */
  val Enter = "ENTER"
  /** Periodic re-probe of the primary while on fallback — still down. */
  val ProbeFailed = "PROBE_FAILED"
  /** Primary came back; fallback released. */
  val Recovered = "RECOVERED"
  /** The primary has been failing for the whole grace window and the fallback has
   *  nothing to serve either, so NOBODY is covering this venue. Distinct from
   *  ENTER, which is the good outcome (something took over); this one is the shape
   *  a venue that has closed — or lost its upstream id — leaves behind. */
  val Uncovered = "UNCOVERED"
}

/**
 * Per-cinema fallback state. The worker owns it (it runs the scrape and decides
 * transitions); the web process reads it for the /uptime page's fallback section.
 * Keyed by `cinema` (the `Cinema.displayName`, same key UptimeMonitor uses) so the
 * two views line up.
 *
 * Source-neutral: a Polish own-site venue falls back to Filmweb, a US chain venue
 * (Alamo/Landmark/…) falls back to the flicks.us aggregator. `fallbackSource`
 * names which — it drives the /uptime "served via <X>" label and the Telegram alert
 * text — and `fallbackRef` carries that source's opaque per-venue handle (a Filmweb
 * numeric id, a flicks slug) for the status page's outbound link.
 *
 * A cinema gets a document only once it has entered fallback at least once — a
 * healthy cinema has no row. `active=false` with history is a cinema that
 * recovered.
 */
case class FallbackState(
  cinema:              String,
  active:              Boolean,
  fallbackSource:      String,             // human name of the fallback feed — "Filmweb", "Flicks", … — shown on /uptime + in alerts
  fallbackRef:         Option[String],     // that feed's opaque per-venue handle (Filmweb id, flicks slug); for the status-page link
  failingSince:        Option[Instant] = None, // when the CURRENT run of continuous primary failures began — the grace clock; we only enter fallback once it has lasted `fallbackAfter`. Persisted so a worker restart doesn't reset it. Cleared on any primary success.
  since:               Option[Instant],   // when the CURRENT active (serving-via-fallback) spell began
  lastReason:          Option[String],
  consecutiveFailures: Int,               // primary failures since entering; drives backoff
  lastPrimaryProbeAt:  Option[Instant],
  nextPrimaryProbeAt:  Option[Instant],   // before this, serve the fallback without re-probing the primary
  updatedAt:           Instant,
  history:             List[FallbackEvent],
  failedRuns:          Int = 0,           // separate failed primary runs in the CURRENT spell, for a run-counting grace (`FallbackAfter.FailedRuns`). Persisted like `failingSince`; cleared on any primary success.
  emptyFallback:       Option[FallbackState.EmptySpell] = None, // the fallback ANSWERED but listed nothing, while the primary was down: corroborates the primary's drop. Cleared when the fallback serves, drops the venue or the primary recovers; a fallback that errors leaves it as it was.
  droppedFallback:     Option[FallbackState.DroppedSpell] = None // the fallback's own page for the venue answered 404/410, while the primary was down: a second listing has dropped the venue. Cleared like `emptyFallback`.
)

object FallbackState {
  /** How long the fallback has been answering "this venue has no screenings" while
   *  the primary was down: first such answer, and the latest one. `lastSeen` lets a
   *  reader tell a spell still being confirmed from one nobody has checked lately. */
  case class EmptySpell(since: Instant, lastSeen: Instant)

  /** How long the fallback has been answering 404/410 for the venue's page while the
   *  primary was down, and its latest answer verbatim (the status and the URL), so a
   *  reader can tell which listing dropped the venue and re-check it. */
  case class DroppedSpell(since: Instant, lastSeen: Instant, error: String)

  /** The state of a venue with no spell yet: not on its fallback, nothing failing, no history. */
  def initial(cinema: String, fallbackSource: String, fallbackRef: Option[String]): FallbackState = FallbackState(
    cinema = cinema, active = false, fallbackSource = fallbackSource, fallbackRef = fallbackRef, failingSince = None, since = None,
    lastReason = None, consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
    updatedAt = Instant.EPOCH, history = Nil
  )

  /** Cap on retained history entries per cinema, oldest dropped first. */
  val MaxHistory: Int = 50

  /** The default fallback feed for venues whose fallback source isn't recorded —
   *  every pre-existing row was a Polish own-site→Filmweb fallback, so old Mongo
   *  documents (written before `fallbackSource` existed) read back as Filmweb. */
  val DefaultSource: String = "Filmweb"
}
