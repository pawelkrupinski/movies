package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.vocabulary.Dependency

/** What a decision's source reads the keys shared by every decision of the stage of ([[HeldAnswers.SourcedKey]]): the
 *  apply's answers ([[HeldAnswers.SnapshotKey]]), the venues' pages ([[FamilyResolveKeys.PageKey]]), and TMDB's and the
 *  venues' lookups ([[HeldLookups.LookupKey]]). */
private[agreement] trait KeySource {
  def answers: AgreementSnapshot
  def venues: IdentityLookups
  def lookups(via: Dependency.Via): IdentityLookups
}
