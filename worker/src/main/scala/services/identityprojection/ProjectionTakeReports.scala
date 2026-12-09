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
   *  decision it replaced and of the one that holds it now, and why it moved ([[TakeCauses]]; `fresh`: the index was built
   *  afresh for this projection, so it knows no listing as re-published). Handed whole to the metrics and to `changeFeed`; its match
   *  changes ([[TakeChange.moved]]) logged one line each (the first [[IdentityProjection.TakeChangesLogged]]) for
   *  drill-down, and summed up in one line by kind and basis; the lines and their fields are [[TakeChangeLines]]'. The
   *  country, build and projection id are every worker log line's own fields. `at`: the projection's one read of the clock (epoch millis). */
  def apply(changed: Seq[TakeChange], resolution: Resolution, stored: Seq[StoredMovieRecord], written: Seq[ProjectedFilm],
            live: LiveProjectionIndex, trigger: String, ownTakes: ProjectionProgress.StoredTakes, build: ProjectionTakeReports.IndexBuild,
            at: Long): Unit = {
    ProjectionTakeReports.of(changed, resolution, stored, written, live, trigger, ownTakes, build, takeLines).foreach(emit(_, live, at))
    ProjectionTakeReports.unplacedLines(live.unplaced, resolution, stored, live, trigger, takeLines).foreach(log)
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

  private def log(line: TakeChangeLines.Line): Unit = tools.LogFields.info(logger.underlyingLogger, line.message, line.fields)
}

object ProjectionTakeReports {
  /** Whether the live index was kept from the last projection or built afresh for this one (which knows no listing as re-published). */
  enum IndexBuild { case Kept, Fresh }
  object IndexBuild {
    def of(previous: ProjectionProgress): IndexBuild = if (previous.hasBuiltOn) Kept else Fresh
  }

  /** What a written projection tells of its take changes: the change list completed (`changes`), the match changes among it
   *  (`takes`) with each one's line and decision (`lines`), the first of those lines logged (`logged`) and the summary of all. */
  final case class Report(decisions: Map[ListingKey, ResolverDecision], changes: Seq[TakeChange], takes: Seq[TakeChange],
                          lines: Seq[(TakeChange, TakeChangeLines.Line, Option[ResolverDecision])], logged: Seq[TakeChangeLines.Line],
                          summary: Option[TakeChangeLines.Line])

  /** The report of `changed`, none when nothing changed. */
  def of(changed: Seq[TakeChange], resolution: Resolution, stored: Seq[StoredMovieRecord], written: Seq[ProjectedFilm],
         live: LiveProjectionIndex, trigger: String, ownTakes: ProjectionProgress.StoredTakes, build: IndexBuild,
         takeLines: TakeChangeLines): Option[Report] =
    Option.when(changed.nonEmpty) {
      val decisions = decisionsOf(resolution, changed.iterator.map(_.listing).toSet)
      lazy val before = stored.iterator.map(r => r.id -> r).toMap
      val reading   = TakeCauses.Reading(id => before.get(FilmId(id)), k => live.listing(k).isDefined, live.publishedAt,
        Option.when(build == IndexBuild.Kept)(live.lastRepublished), k => decisions.get(k).fold(Seq.empty[ListingKey])(_.members), trigger,
        ownTakes == ProjectionProgress.StoredTakes.Own)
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
        (t, takeLines.of(t, t.previousFilm.flatMap(id => before.get(FilmId(id))).map(_.title),
          now.get(t.listing).map(f => f.id.value -> f.title), decisions.get(t.listing), live.listing(t.listing),
          live.priorTake(t.listing), Some(trigger)), decisions.get(t.listing))
      }
      val logged    = lines.take(IdentityProjection.TakeChangesLogged).map(_._2)
      Report(decisions, changes, takes, lines, logged, Option.when(takes.nonEmpty)(takeLines.summary(takes, logged.size)))
    }

  /** The lines of each listing still published that the writes left on no film ([[LiveProjectionIndex.unplaced]]): no take
   *  change, so a line of its own, naming the listing and the film it left ([[TakeChangeLines.unplaced]]). */
  def unplacedLines(unplaced: Seq[TakeChange.Unplaced], resolution: Resolution, stored: Seq[StoredMovieRecord],
                    live: LiveProjectionIndex, trigger: String, takeLines: TakeChangeLines): Seq[TakeChangeLines.Line] =
    if (unplaced.isEmpty) Nil
    else {
      val decisions = decisionsOf(resolution, unplaced.iterator.map(_.listing).toSet)
      val titles    = stored.iterator.map(r => r.id.value -> r.title).toMap
      unplaced.take(IdentityProjection.TakeChangesLogged).map(u =>
        takeLines.unplaced(u, titles.get(u.film), decisions.get(u.listing), live.listing(u.listing), Some(trigger)))
    }

  /** The decision naming each of `wanted`. */
  private def decisionsOf(resolution: Resolution, wanted: Set[ListingKey]): Map[ListingKey, ResolverDecision] =
    resolution.decisions.iterator.flatMap(d => d.members.iterator.filter(wanted).map(_ -> d)).toMap
}
