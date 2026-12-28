package services.identity.agreement

import models.ListingKey
import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.VoterFamily

/** The stage's reading of a film the MODEL took against the evidence that can contradict it ([[Correction]]): the
 *  stored correction while it stands, else the relay, the venue posters, the venues' programmes on `listedOn`'s site and
 *  the families read anew ([[CorrectionReading]]). It reads through `evidence` ([[AgreementEvidence]]) and the take's
 *  `candidates`, finds and files its
 *  corrections among the stage's `verdicts` — one decided under other rules than `decidedUnder` read again — asks the
 *  families of a take met in a new shape `inline`.
 *  What a correction still waits on is kept here ([[correctionWaits]]). */
private[agreement] final class AgreementCorrections(evidence: AgreementEvidence, candidates: AgreementCandidates, verdicts: VerdictIndex,
                                                   inline: InlineAsker, decidedUnder: String,
                                                   listedOn: Option[VoterFamily]) {

  /** The evidence against a take, read afresh ([[CorrectionReading.correctionOf]]). */
  private val reading = new CorrectionReading(evidence, listedOn)

  /** What a correction still waiting on an answer asks, by its stored id, at the digest of the take's listings it was
   *  read at: a take's posters, families' questions and finds while the backfill hashes them — none kept once its
   *  evidence is all answered, nor once the take's listings move. */
  val correctionWaits: scala.collection.concurrent.TrieMap[String, ClusterWait] = scala.collection.concurrent.TrieMap.empty

  /** The correction held for the take `key` names over listings digesting to `digest` ([[VerdictIndex.heldFor]]): one
   *  found under another key filed under this one, what it waited on not carried. */
  private def heldFor(key: String, digest: Long, pass: AgreementPass): Option[StoredVerdict] =
    verdicts.heldFor(key, digest, { under => pass.moved += under; correctionWaits -= key })

  /** A film the model took by its own rules — what [[Correction]] reads the evidence against. */
  def correctable(decision: ResolverDecision): Boolean =
    decision.film.isDefined && decision.members.nonEmpty &&
      (decision.basis == ResolverDecision.Basis.OwnMatch || decision.basis == ResolverDecision.Basis.PooledMatch)
  def correctability(decision: ResolverDecision): AgreementCorrections.Correctable =
    if correctable(decision) then AgreementCorrections.Correctable.Yes else AgreementCorrections.Correctable.No

  /** The model's take, withdrawn or switched where the evidence against it says so ([[Correction.decide]]): the stored
   *  correction while its listings and rules stand and none of the answers it read was filed again since it was checked
   *  — at boot, every stored one stands, as a stored verdict does — else read anew: at once when no decided correction
   *  stands for it (never read at this shape, or read waiting on an answer), else while the apply's `fresh` budget lasts
   *  ([[AgreementStage.CorrectionsPerApply]]; a take beyond it stands as last decided until a later apply, never as the
   *  model took it). What it waits on is noted in `pass` to ask: the families' questions, the IMDb ids, the posters. */
  def corrected(decision: ResolverDecision, listingOf: ListingKey => Option[Listing], key: String, pass: AgreementPass): ResolverDecision = {
    val digest = StoredCorrection.digestOf(decision, listingOf)
    // what the correction waited on was read at one shape of the take: another's is no wait of this one
    correctionWaits.get(key).filter(_.listings != digest).foreach(_ => correctionWaits -= key)
    val take   = CorrectionRounds.ModelTake(key, digest, heldFor(key, digest, pass), correctionWaits.get(key), decidedUnder, pass.freshLeft)
    val source = new CorrectionSource(evidence, candidates, verdicts, inline, decision, listingOf, key, digest, pass)
    // the families read once a take's correction is read afresh, never for a take its stored correction stands for
    lazy val families = source.families
    val outcome  = HeldAnswers.rounds(KeySource.read(source))(
      CorrectionRounds.decided(_, take, reading.correctionOf(_, source.model, source.cluster, families)))._1
    applied(take, outcome, pass).fold(decision)(_.takenAs(decision))
  }

  /** `outcome`'s changes made, in the apply `pass`, the index and the waits — what the take waits on now noted in `pass`
   *  to ask: the families' questions, the IMDb ids, the posters; its correction. */
  private def applied(take: CorrectionRounds.ModelTake, outcome: CorrectionRounds.Outcome, pass: AgreementPass): Option[StoredCorrection] = {
    if outcome.spendsFresh then { pass.fresh(): Unit } // spending one from the budget is the work; its grant was decided with the outcome
    outcome.afresh.foreach(filed(take, _, pass))
    correctionWaits.get(take.key).foreach(wait => pass.waitedOn(wait))
    outcome.correction
  }

  /** A correction read afresh, stored with its receipt and checked at the apply's version, what it waits on kept. */
  private def filed(take: CorrectionRounds.ModelTake, afresh: CorrectionFiling, pass: AgreementPass): Unit = {
    import take.{key, digest}
    val verdict = afresh.verdict(key, digest, decidedUnder)
    if !verdicts.get(key).contains(verdict) then { pass.moved += verdict; verdicts.file(verdict) }
    verdicts.check(key, digest, pass.version)
    afresh.waiting.fold(correctionWaits -= key: Unit)(correctionWaits(key) = _)
  }
}

private[agreement] object AgreementCorrections {
  /** Whether a model take may be corrected ([[AgreementCorrections.correctable]]). */
  enum Correctable derives CanEqual { case Yes, No }
}
