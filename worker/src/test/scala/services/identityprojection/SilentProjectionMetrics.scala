package services.identityprojection

import services.identity.{Regroupings, TakeChange, TakeReversals}

/** A report that says nothing: a spec records from it by overriding only the calls it reads. */
abstract class SilentProjectionMetrics extends IdentityProjectionMetrics {
  def projected(films: Int, listings: Int, regroupings: Regroupings, seconds: Double): Unit = ()
  def refused(reason: IdentityProjectionMetrics.Refusal): Unit = ()
  def drifted(films: Int): Unit = ()
  def reconciled(reconciliation: IdentityProjectionMetrics.Reconciliation): Unit = ()
  def takesChanged(changes: Seq[TakeChange]): Unit = ()
  def takesReversed(reversals: Seq[TakeReversals.Reversal]): Unit = ()
  def agreementPhase(mode: String, phase: ProjectionPhase): Unit = ()
}
