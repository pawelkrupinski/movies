package services.identityprojection

import services.tmdb.TakeHistory
import models.ListingKey
import models.{FilmId, StoredMovieRecord}
import services.identity.*
import services.identity.measures.{Resolution, ResolverDecision}
/** How a written identity projection's take changes are told ([[IdentityProjection]]): to the metrics (the changes, and
 *  those that undid the listing's last change, `reversals`), the change feed, the log (a line each, then a summary) and the
 *  take history. Logs under the projection's `logger`. */
final class ProjectionTakeReports(metrics: IdentityProjectionMetrics, changeFeed: (Seq[TakeChange], Long) => Unit,
                                                    takeLines: TakeChangeLines, takeHistory: TakeHistory, reversals: TakeReversals,
                                                    logger: play.api.Logger) {

  /** The projection's CHANGE LIST ([[LiveProjectionIndex.written]]: each listing whose stored film the writes moved to
   *  another TMDB film, or placed on one for the first time — what the site shows for it, read off the store as written,
   *  so a film the store declined changes no take until a later projection writes it), each with the basis of the
   *  decision it replaced and of the one that holds it now, and why it moved ([[TakeCauses]]: told by what the projection before
   *  `run` left -- whether the stored films hold this process's own takes, and whether the index was kept from it, one built
   *  afresh knowing no listing as re-published). Handed whole to the metrics and to `changeFeed`; its match
   *  changes ([[TakeChange.moved]]) logged one line each (the first [[ProjectionTakeReports.TakeChangesLogged]]) for
   *  drill-down, and summed up in one line by kind and basis; the lines and their fields are [[TakeChangeLines]]'. The
   *  country, build and projection id are every worker log line's own fields. */
  def apply(run: ProjectionRun, changed: Seq[TakeChange], resolution: Resolution, written: Seq[ProjectedFilm],
            live: LiveProjectionIndex, trigger: String): Unit = {
    reportOf(run, changed, resolution, written, live, trigger).foreach(emit(_, live, run.at.toEpochMilli))
    ProjectionTakeReports.unplacedLines(live.unplaced, resolution, run.stored, live, trigger, takeLines).foreach(log)
  }

  /** The report of `changed`, none when nothing changed. */
  private def reportOf(run: ProjectionRun, changed: Seq[TakeChange], resolution: Resolution, written: Seq[ProjectedFilm],
                       live: LiveProjectionIndex, trigger: String): Option[ProjectionTakeReports.Report] =
    Option.when(changed.nonEmpty) {
      val decisions = ProjectionTakeReports.decisionsOf(resolution, changed.iterator.map(_.listing).toSet)
      lazy val before = run.stored.iterator.map(r => r.id -> r).toMap
      val reading   = TakeCauses.Reading(id => before.get(id), k => live.listing(k).isDefined, live.publishedAt,
        Option.when(run.previous.hasBuiltOn)(live.lastRepublished), k => decisions.get(k).fold(Seq.empty[ListingKey])(_.members), trigger,
        run.previous.ownTakes == ProjectionProgress.StoredTakes.Own)
      val changes   = changed.map { t =>
        val prior = live.priorTake(t.listing)
        val take  = t.copy(basisBefore = prior.map(_.basis), basisAfter = decisions.get(t.listing).map(_.basis), prior = prior,
          published = live.listing(t.listing), formerly = live.formerly(t.listing), trigger = Some(trigger))
        take.copy(cause = TakeCauses.of(take, reading))
      }
      val takes     = changes.filter(_.moved)
      val moved     = takes.iterator.map(_.listing).toSet
      val now       = written.iterator.flatMap(f => f.members.iterator.filter(moved).map(_ -> f)).toMap
      val lines     = takes.map { t =>
        (t, takeLines.of(t, t.previousFilm.flatMap(before.get).map(_.title),
          now.get(t.listing).map(f => f.id.value -> f.title), decisions.get(t.listing)), decisions.get(t.listing))
      }
      val logged    = lines.take(ProjectionTakeReports.TakeChangesLogged).map(_._2)
      ProjectionTakeReports.Report(decisions, changes, takes, lines, logged, Option.when(takes.nonEmpty)(takeLines.summary(takes, logged.size)))
    }

  /** `report` told: to the metrics and the change feed, the reversals it makes noted at `at` (epoch millis, the projection's
   *  one read of the clock), its lines and summary logged and the takes kept in the history. */
  private def emit(report: ProjectionTakeReports.Report, live: LiveProjectionIndex, at: Long): Unit = {
    metrics.takesChanged(report.changes)
    changeFeed(report.changes, at)
    metrics.takesReversed(reversals.note(report.takes, report.decisions.get(_), at))
    report.logged.foreach(log)
    report.summary.foreach(log)
    takeHistory.kept(report.lines, live.listing, at)
  }

  private def log(line: TakeChangeLines.Line): Unit = tools.LogFields.logInfo(logger.underlyingLogger, line.message, line.fields)
}

object ProjectionTakeReports {
  /** How many take changes one projection logs a line each for; past it, the tick's summary line counts the rest by
   *  kind and basis, and the counter has them all. Ten times the most one tick moved in the week to 2026-10-14 (211,
   *  worker-uk; p50 1, the other countries ≤ 13), so an ordinary bad deploy is logged whole: what a capped line hid
   *  was exactly the drill-down a burst needs. A resolver change re-taking a whole country (~10k listings) still logs
   *  no more than ~2.5 MB of lines. */
  private[services] val TakeChangesLogged = 2000

  /** What a written projection tells of its take changes: the change list completed (`changes`), the match changes among it
   *  (`takes`) with each one's line and decision (`lines`), the first of those lines logged (`logged`) and the summary of all. */
  final case class Report(decisions: Map[ListingKey, ResolverDecision], changes: Seq[TakeChange], takes: Seq[TakeChange],
                          lines: Seq[(TakeChange, TakeChangeLines.Line, Option[ResolverDecision])], logged: Seq[TakeChangeLines.Line],
                          summary: Option[TakeChangeLines.Line])

  /** The lines of each listing still published that the writes left on no film ([[LiveProjectionIndex.unplaced]]): no take
   *  change, so a line of its own, naming the listing and the film it left ([[TakeChangeLines.unplaced]]). */
  def unplacedLines(unplaced: Seq[TakeChange.Unplaced], resolution: Resolution, stored: Seq[StoredMovieRecord],
                    live: LiveProjectionIndex, trigger: String, takeLines: TakeChangeLines): Seq[TakeChangeLines.Line] = {
    // read only for a listing left unplaced: a projection that left none reads neither
    lazy val decisions = decisionsOf(resolution, unplaced.iterator.map(_.listing).toSet)
    lazy val titles    = stored.iterator.map(r => r.id -> r.title).toMap
    unplaced.take(ProjectionTakeReports.TakeChangesLogged).map(u =>
      takeLines.unplaced(u, titles.get(u.film), decisions.get(u.listing), live.listing(u.listing), Some(trigger)))
  }

  /** The decision naming each of `wanted`. */
  private def decisionsOf(resolution: Resolution, wanted: Set[ListingKey]): Map[ListingKey, ResolverDecision] =
    resolution.decisions.iterator.flatMap(d => d.members.iterator.filter(wanted).map(_ -> d)).toMap
}
