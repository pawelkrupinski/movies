package services.readmodel

import models.StoredMovieRecord
import play.api.Logging
import services.evidence.LatestTitleYear
import services.movies.MovieRepository
import tools.{ChangeStreamLiveness, ScanOutcome}
import tools.concurrent.AtomicState

/** THE SELF-HEAL FOR A SILENT CHANGE STREAM, run by each prune sweep ([[CorpusSweep]]). A terminal
 *  cursor error reopens itself; a cursor that is open and delivering nothing — a server-side stall,
 *  a stale resume position after a migration — reopens nothing, and the sweep healed a MISSING card
 *  or venue but never re-projected a CHANGED row, so the site served stale ratings and showtimes
 *  until someone restarted the worker. Every row written after the `movies` cursor's last
 *  delivered event is what that cursor has failed to deliver; re-project exactly those. Bounded to
 *  the rows that moved: `updatedAt` is indexed, and in steady state — a live cursor delivers a
 *  write within seconds — the read returns nothing. Whole rows (showtimes included) from a full
 *  stitch, so the projection is the one the stream would have made. Independent of whether the
 *  sweep's own scan completed: it is its own bounded read, and a stale card is a stale card
 *  whether or not the prune could run.
 *
 *  A catch-up that re-projected every row it read raises the floor to the instant its read
 *  started, so while the cursor STAYS dead each sweep reads only what was written since the last
 *  one — not the same rows again, which on a cursor subscribed after the corpus was written was
 *  the whole corpus every sweep. A row whose projection threw holds the floor where it was, so the
 *  next sweep reads it again. The alert on the cursor's age (the DELIVERY floor, which a catch-up
 *  never moves) is what ends the state. Only while a movies cursor is SUBSCRIBED: a repository
 *  that never opened one (a test wiring, a Mongo-less boot) has promised no deliveries, and the
 *  prune must stay the id-only sweep it is there.
 *
 *  Logs as the sweeper it runs for. */
private[readmodel] final class SweepCatchUp(projection: SweptProjection, override protected val logger: play.api.Logger)
    extends ContinuingSteps with Logging {
  import ReadModelProjectionMetrics.ProjectTrigger

  /** Re-project what the `movies` cursor has not delivered, holding the projection a row at a time. */
  def catchUpUndelivered(kind: String)(using LatestTitleYear): Unit = {
    val liveness = projection.movieRepository.changeStreamLiveness
    if liveness.isWatching(ChangeStreamLiveness.Movies) then passOver(kind, liveness)
  }

  private def passOver(kind: String, liveness: ChangeStreamLiveness)(using LatestTitleYear): Unit = {
    val readFrom = liveness.now()
    val pass     = new CatchUpPass(kind, liveness.catchUpFloor(ChangeStreamLiveness.Movies), backlogOf(liveness.appliedThrough(liveness.lastTicket)))
    val tally    = pass.run()
    if tally.caughtUpAll then liveness.caughtUp(ChangeStreamLiveness.Movies, readFrom)
    projection.metrics.recordCatchUp(tally.caughtUp)
    reportCaughtUp(kind, tally.caughtUp, pass.floor)
  }

  private def backlogOf(applied: Boolean): CatchUpTally.Backlog = if applied then CatchUpTally.Backlog.Applied else CatchUpTally.Backlog.Queued

  private def reportCaughtUp(kind: String, caughtUp: Int, floor: java.time.Instant): Unit =
    if caughtUp > 0 then
      logger.warn(s"read-model $kind sweep: re-projected $caughtUp row(s) written since the movies change stream last " +
        s"delivered ($floor) — the cursor is open but not delivering them.")

  /** One [[catchUpUndelivered]]'s reads past `floor`. `backlog`: whether every event the cursors delivered before it
   *  had been applied when it began — else an overlap row may be a LIVE cursor's, its apply still queued, no miss. */
  private final class CatchUpPass(kind: String, val floor: java.time.Instant, backlog: CatchUpTally.Backlog) {
    // The pass's tally: an immutable value, changed by its own pure steps and read once at the end.
    private val tally = new AtomicState(CatchUpTally.empty)

    /** Every row stamped past the floor: what the cursor has not been seen to deliver. …and the overlap under it: a
     *  write stamped under the floor may have committed after the last catch-up's scan (`MovieRepository.CatchUpOverlap`).
     *  A row there the stream or the last catch-up already projected writes nothing again; only one whose projection was
     *  stale counts as caught up, and only while no delivered event still waits for its apply (`backlog`).
     *  The tally of the pass, whose scans were complete or not. */
    def run()(using LatestTitleYear): CatchUpTally = {
      val scanned = projection.movieRepository.foreachRecordUpdatedSince(floor) { row => tally.update(_.seen(row.id.value)); catchUp(row)(_ => true) }
        .andThen(projection.movieRepository.foreachRecordUpdatedSince(floor.minus(MovieRepository.CatchUpOverlap)) { row =>
          if tally.get.unseen(row.id.value) then catchUp(row)(CatchUpTally.countsOverlap(_, backlog))
        })
      tally.get.scanned(scanned)
    }

    private def catchUp(row: StoredMovieRecord)(counted: Int => Boolean)(using LatestTitleYear): Unit =
      if row.readyToProject then {
        val written = continuing(s"read-model $kind: a row written since the change stream last delivered failed to project") {
          projection.exclusively(projection.projectRow(row, ProjectTrigger.CatchUp)) }
        tally.update(t => written.fold(t.threw)(w => t.afterProjecting(w, counted)))
      }
  }
}

/** What one catch-up pass has seen and done: the rows it read, how many it re-projected, how many projections threw,
 *  and how its scans ended (none yet: not scanned). */
private[readmodel] final case class CatchUpTally(past: Set[String], caughtUp: Int, failures: Int, scan: Option[ScanOutcome]) {
  def unseen(row: String): Boolean                       = !past(row)
  def seen(row: String): CatchUpTally                    = copy(past = past + row)
  /** After a row's projection that counted as caught up. */
  def reprojected: CatchUpTally                          = copy(caughtUp = caughtUp + 1)
  /** After a row's projection wrote `written` documents: caught up when `counted` says so. */
  def afterProjecting(written: Int, counted: Int => Boolean): CatchUpTally = if counted(written) then reprojected else this
  /** After a row's projection threw. */
  def threw: CatchUpTally                                = copy(failures = failures + 1)
  def scanned(outcome: ScanOutcome): CatchUpTally        = copy(scan = Some(outcome))
  /** Whether the floor may rise: every row read was re-projected. */
  def caughtUpAll: Boolean                               = scan.exists(_.isComplete) && failures == 0
}

private[readmodel] object CatchUpTally {
  val empty: CatchUpTally = CatchUpTally(Set.empty, 0, failures = 0, scan = None)

  /** Whether every event the cursors delivered before a pass had been applied when it began. */
  enum Backlog derives CanEqual { case Applied, Queued }

  /** Whether a row of the overlap, whose re-projection wrote `written` documents, was a miss: it wrote something, and no
   *  delivered event still waits for its apply (`backlog`). */
  def countsOverlap(written: Int, backlog: Backlog): Boolean = written > 0 && backlog == Backlog.Applied
}
