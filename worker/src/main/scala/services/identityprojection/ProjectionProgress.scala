package services.identityprojection

/** What one projection leaves for the next ([[IdentityProjection]]), as a value its pure transitions move: the shrinks the guard
 *  has held back in a row, the scoped periodic projections run since the whole corpus's, whether the stored films hold this
 *  process's own takes, what the last projection wrote to build on (none: the next reads and projects the whole corpus) and
 *  whether the period has asked for its first projection. Held by the projection's one writer in an atomic cell. */
private[services] final case class ProjectionProgress(consecutiveShrinks: Int = 0, scopedSinceWhole: Int = 0, ownTakes: ProjectionProgress.StoredTakes = ProjectionProgress.StoredTakes.Foreign,
                                                      lastWrite: Option[ProjectionProgress.Last] = None, periodAsked: Boolean) {
  /** A projection begins: until it has written everything it planned, there is nothing to build on. */
  def begun: ProjectionProgress = copy(lastWrite = None)

  /** The period asked for a projection. */
  def asked: ProjectionProgress = copy(periodAsked = true)

  /** A refusal wrote nothing: with the stored films `AsLastLeft`, what the last projection left (`previous`) is still what they are of. */
  def refused(stored: ProjectionProgress.StoredFilms, previous: ProjectionProgress): ProjectionProgress =
    if stored == ProjectionProgress.StoredFilms.AsLastLeft then copy(lastWrite = previous.lastWrite) else this

  /** Whether the last projection wrote everything it planned: the next builds on it. */
  def hasBuiltOn: Boolean = lastWrite.isDefined

  /** Whether the last projection wrote everything it planned and left a FilmId map of `counters` counters. */
  def buildsOn(counters: Int): Boolean = lastWrite.exists(_.counters == counters)

  /** The shrink guard's `refusal` (none: nothing shrinks) held back, with its number in the row, while fewer than `grace`
   *  shrinks were held in a row; none: the projection is written, the refusal (if any) let through by the spent grace. */
  def held(refusal: Option[String], grace: Int): Option[(String, Int)] =
    refusal.filter(_ => consecutiveShrinks < grace).map(_ -> (consecutiveShrinks + 1))

  /** The guard held a shrink back. */
  def shrunk: ProjectionProgress = copy(consecutiveShrinks = consecutiveShrinks + 1)

  /** The projection was written, whatever the guard had held before. */
  def unshrunk: ProjectionProgress = copy(consecutiveShrinks = 0)

  /** Every write was taken (of `scope`, run as `mode`): the next projection builds on `counters` FilmId counters; the hour
   *  between two reconciles is counted in periodic projections of a scope, one run on scrapes counts none. */
  def committed(scope: services.identity.ProjectionScope, mode: IdentityProjection.Mode, counters: Int): ProjectionProgress =
    copy(ownTakes = ProjectionProgress.StoredTakes.Own, lastWrite = Some(ProjectionProgress.Last(counters)),
      scopedSinceWhole = if scope.whole then 0 else if mode.periodic then scopedSinceWhole + 1 else scopedSinceWhole)
}

private[services] object ProjectionProgress {
  /** A process's first projection's: nothing shrunk or scoped yet, foreign takes stored, nothing written, nothing asked. */
  val Initial: ProjectionProgress = ProjectionProgress(periodAsked = false)

  /** That the last projection wrote everything it planned, and the FilmId map's size once it had. */
  final case class Last(counters: Int)

  /** Whether the stored films hold this process's own takes (what the LAST projection left). */
  enum StoredTakes derives CanEqual { case Own, Foreign }

  /** What a refusal leaves of the stored films: still as the last projection left them, or no longer known. */
  enum StoredFilms derives CanEqual { case AsLastLeft, Unknown }
}
