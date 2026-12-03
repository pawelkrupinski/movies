package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.vocabulary.Dependency

/** What a decision's source reads the keys shared by every decision of the stage of ([[HeldAnswers.SourcedKey]]): the
 *  apply's answers ([[HeldAnswers.SnapshotKey]]), the venues' pages ([[FamilyResolveKeys.PageKey]]), and TMDB's and the
 *  venues' lookups ([[HeldLookups.LookupKey]]), TMDB's reads tracked among the apply's (`tmdbReads`). */
private[agreement] trait KeySource {
  def answers: AgreementSnapshot
  def venues: IdentityLookups
  def tmdbReads: TmdbReadTracking
  /** The lookups `via` names: TMDB's as the apply's answers hold them, or the venues'. */
  final def lookups(via: Dependency.Via): IdentityLookups =
    if (via == Dependency.Via.Tmdb) answers.tmdb.getOrElse(venues) else venues
}

private[agreement] object KeySource {
  /** A round of `keys` read of `source`, their answers in the keys' order: TMDB's and the venues' lookups among them
   *  fetched side by side first ([[HeldLookups.fetched]]), then each read ([[HeldAnswers.SourcedKey]]). */
  def read[S <: KeySource](source: S)(keys: Seq[HeldAnswers.SourcedKey[?, S]]): Seq[Any] = {
    HeldLookups.fetched(keys, source)
    keys.map(_.readIn(source))
  }
}
