package services.identityprojection

/** What one projection leaves for the next ([[IdentityProjection]]), as a value its pure transitions move: the shrinks the guard
 *  has held back in a row, the scoped periodic projections run since the whole corpus's, whether the stored films hold this
 *  process's own takes, what the last projection wrote to build on (none: the next reads and projects the whole corpus) and
 *  whether the period has asked for its first projection. Held by the projection's one writer in an atomic cell. */
private[services] final case class ProjectionProgress(consecutiveShrinks: Int = 0, scopedSinceWhole: Int = 0, ownTakes: Boolean = false,
                                                      last: Option[ProjectionProgress.Last] = None, periodAsked: Boolean = false) {
  /** A projection begins: until it has written everything it planned, there is nothing to build on. */
  def begun: ProjectionProgress = copy(last = None)

  /** The period asked for a projection. */
  def asked: ProjectionProgress = copy(periodAsked = true)

  /** A refusal wrote nothing: with `keep`, what the last projection left (`previous`) is still what the stored films are of. */
  def refused(keep: Boolean, previous: ProjectionProgress): ProjectionProgress = if (keep) copy(last = previous.last) else this

  /** Whether the last projection wrote everything it planned: the next builds on it. */
  def hasBuiltOn: Boolean = last.isDefined

  /** Whether the last projection wrote everything it planned and left a FilmId map of `counters` counters. */
  def buildsOn(counters: Int): Boolean = last.exists(_.counters == counters)

  /** What a projection of the whole corpus or a scope goes on to do once written ([[AfterWrite.run]]), decided from its scope
   *  and what the store declined. */
  def afterWrite(whole: Boolean, periodic: Boolean, reconciling: Boolean, reconcile: Boolean, declined: Int)(
    suspects: => Unit, reconciled: Boolean => Unit, drift: => Unit, told: => Unit, commit: => Unit): Unit =
    AfterWrite.of(whole, periodic, reconciling, reconcile, declined).run(suspects, reconciled, drift, told, commit)

  /** What the shrink guard's `refusal` (none: nothing shrinks) makes of the projection, `grace` the most shrinks held back in a
   *  row: `held` (the refusal and its number in the row) or `written` (the refusal the grace let through, if any). */
  def guarded[A](refusal: Option[String], grace: Int)(held: (String, Int) => A, written: Option[String] => A): A =
    ShrinkVerdict.of(refusal, consecutiveShrinks, grace) match {
      case ShrinkVerdict.Hold(why, number) => held(why, number)
      case ShrinkVerdict.Write(warned)     => written(warned)
    }

  /** The guard held a shrink back. */
  def shrunk: ProjectionProgress = copy(consecutiveShrinks = consecutiveShrinks + 1)

  /** The projection was written, whatever the guard had held before. */
  def unshrunk: ProjectionProgress = copy(consecutiveShrinks = 0)

  /** Every write was taken: the next projection builds on `counters` FilmId counters; the hour between two reconciles is
   *  counted in periodic projections of a scope, one run on scrapes counts none. */
  def committed(whole: Boolean, periodic: Boolean, counters: Int): ProjectionProgress =
    copy(ownTakes = true, last = Some(ProjectionProgress.Last(counters)),
      scopedSinceWhole = if (whole) 0 else if (periodic) scopedSinceWhole + 1 else scopedSinceWhole)
}

private[services] object ProjectionProgress {
  /** That the last projection wrote everything it planned, and the FilmId map's size once it had. */
  final case class Last(counters: Int)
}

/** What the shrink guard's answer means for a projection: held back as the `refusal`-th in a row, or written (`warned`: the
 *  refusal the grace let through). */
private[services] enum ShrinkVerdict {
  case Hold(why: String, refusal: Int)
  case Write(warned: Option[String])
}

private[services] object ShrinkVerdict {
  /** The verdict on the guard's `refusal` (none: nothing shrinks), `held` shrinks already held back and `grace` the most held. */
  def of(refusal: Option[String], held: Int, grace: Int): ShrinkVerdict = refusal match {
    case Some(why) if held < grace => Hold(why, held + 1)
    case other                     => Write(other)
  }
}

/** What a written projection goes on to do, decided from its scope and its write's answer. */
private[services] final case class AfterWrite(handsSuspects: Boolean, reconciled: Option[Boolean], checksDrift: Boolean, commits: Boolean) {
  /** Do it, in order: `suspects` counted, a reconcile `reconciled` (measured or not) and its `drift` checked, then `told` (the take
   *  reports, which follow what was written), and `commit` what the next projection builds on only when no write was declined. */
  def run(suspects: => Unit, reconciled: Boolean => Unit, drift: => Unit, told: => Unit, commit: => Unit): Unit = {
    if (handsSuspects) suspects
    this.reconciled.foreach(reconciled)
    if (checksDrift) drift
    told
    if (commits) commit
  }
}

private[services] object AfterWrite {
  /** Of a projection of the whole corpus (`whole`) run on the period (`periodic`) that `reconciling` (with a scope to measure
   *  its drift against: `reconcile`) and left `declined` films unwritten. */
  def of(whole: Boolean, periodic: Boolean, reconciling: Boolean, reconcile: Boolean, declined: Int): AfterWrite =
    AfterWrite(whole && periodic, Option.when(reconciling)(reconcile), reconcile, declined == 0)
}
