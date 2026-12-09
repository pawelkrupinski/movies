package services.identityprojection

/** What one projection leaves for the next ([[IdentityProjection]]), as a value its pure transitions move: the shrinks the guard
 *  has held back in a row, the scoped periodic projections run since the whole corpus's, whether the stored films hold this
 *  process's own takes, what the last projection wrote to build on (none: the next reads and projects the whole corpus) and
 *  whether the period has asked for its first projection. Held by the projection's one writer in an atomic cell. */
private[services] final case class ProjectionProgress(consecutiveShrinks: Int = 0, scopedSinceWhole: Int = 0, ownTakes: Boolean = false,
                                                      lastWrite: Option[ProjectionProgress.Last] = None, periodAsked: Boolean = false) {
  /** A projection begins: until it has written everything it planned, there is nothing to build on. */
  def begun: ProjectionProgress = copy(lastWrite = None)

  /** The period asked for a projection. */
  def asked: ProjectionProgress = copy(periodAsked = true)

  /** A refusal wrote nothing: with `keep`, what the last projection left (`previous`) is still what the stored films are of. */
  def refused(keep: Boolean, previous: ProjectionProgress): ProjectionProgress = if (keep) copy(lastWrite = previous.lastWrite) else this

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

  /** Every write was taken: the next projection builds on `counters` FilmId counters; the hour between two reconciles is
   *  counted in periodic projections of a scope, one run on scrapes counts none. */
  def committed(whole: Boolean, periodic: Boolean, counters: Int): ProjectionProgress =
    copy(ownTakes = true, lastWrite = Some(ProjectionProgress.Last(counters)),
      scopedSinceWhole = if (whole) 0 else if (periodic) scopedSinceWhole + 1 else scopedSinceWhole)
}

private[services] object ProjectionProgress {
  /** That the last projection wrote everything it planned, and the FilmId map's size once it had. */
  final case class Last(counters: Int)
}
