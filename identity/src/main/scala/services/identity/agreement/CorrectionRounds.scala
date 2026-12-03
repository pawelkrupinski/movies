package services.identity.agreement

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.Question

/** A model take's CORRECTION decided in rounds over what it reads ([[CorrectionKey]], [[HeldAnswers]]): a function of
 *  what it reads, returning what it changes ([[CorrectionRounds.Outcome]]) for its orchestrator
 *  ([[AgreementCorrections.corrected]]) to make once it is decided. */
private[agreement] object CorrectionRounds {
  /** What a model take's correction is decided over besides what it reads: its stored id `key`, its listings' `digest`,
   *  the correction `found` for it and what it was `waiting` on, the rules verdicts are decided under now, and whether
   *  the apply's budget of fresh reads has one left ([[AgreementPass.freshLeft]]). */
  final case class ModelTake(key: String, digest: Long, found: Option[StoredVerdict], waiting: Option[ClusterWait], decidedUnder: String,
                        freshLeft: Boolean)

  /** The correction the take is taken by, if any; whether deciding it spent the budget of fresh reads, and the one read
   *  afresh to store. */
  final case class Outcome(correction: Option[StoredCorrection], spendsFresh: Boolean = false, afresh: Option[CorrectionFiling] = None)

  /** The model's take, withdrawn or switched where the evidence against it says so ([[Correction.decide]]): the stored
   *  correction while its listings and rules stand and none of the answers it read was filed again since it was checked
   *  — at boot, every stored one stands, as a stored verdict does — else read anew: at once when no decided correction
   *  stands for it (never read at this shape, or read waiting on an answer), else while the apply's `fresh` budget lasts
   *  ([[AgreementStage.CorrectionsPerApply]]; a take beyond it stands as last decided until a later apply, never as the
   *  model took it). A function of what it reads (`held`): read in rounds ([[HeldAnswers.decided]]), it changes nothing;
   *  read afresh, its evidence is `read` over the same answers ([[CorrectionReading.correctionOf]]). */
  def decided(held: HeldAnswers, take: ModelTake, read: HeldAnswers => CorrectionKeys.Read): Outcome = {
    // what stands while the budget is spent: a correction decided over the same listings, under any rules. A take with
    // none — never read at this shape, or read waiting on an answer — would be served as the model took it until a
    // later apply's budget reached it, then corrected at an apply where none of its inputs moved: an interim take
    val standing = take.found.flatMap(_.correction).filterNot(_.waiting)
    kept(held, take).map(kept => Outcome(Some(kept))).getOrElse {
      if (standing.isEmpty || take.freshLeft) afresh(held, take, read).copy(spendsFresh = standing.isDefined)
      // not read afresh this apply — its budget spent, a deploy's new rules having made every stored verdict stale — it
      // stands as last decided over the same listings, never as the model took it: else the boot's whole projection put
      // the model's take back and a later apply corrected it again, a flip per deploy (UK Chichester's "The Ties That Bind
      // Us", 18 of them). Left unchecked, it is read afresh once an apply's budget reaches it.
      else Outcome(standing, spendsFresh = true)
    }
  }

  /** The take's stored correction while it stands: decided under these rules over the same listings, not waiting on what
   *  was all attempted since, and none of its reads filed since it was checked ([[Memo.clean]]). One waiting on an answer
   *  is read again unless what it asks is known — after a restart it is not — and once all it waits on was attempted (the
   *  settle rule: decided on what it has); a TMDB find it waits on is filed among the answers' changes as the families'
   *  answers are, and read again like them. */
  private def kept(held: HeldAnswers, take: ModelTake): Option[StoredCorrection] =
    take.found.filter(_.rules == take.decidedUnder).flatMap(_.correction.filter { correction =>
      !(correction.waiting && take.waiting.forall(waits => held(HeldAnswers.AllTried(waits.gaps)))) && held(CorrectionKeys.Clean)
    })

  /** The take's correction read afresh (`read`) — its families asked inline when its shape is new, in its own rounds
   *  ([[InlineAsker.decided]]) — with its receipt, what it waits on kept. */
  private def afresh(held: HeldAnswers, take: ModelTake, read: HeldAnswers => CorrectionKeys.Read): Outcome = {
    val first  = read(held)
    val asking = unasked(held, first, Set.empty)
    val now    =
      if (asking.isEmpty || !held(CorrectionKeys.NewShape)) first
      else InlineAsker.decided(held, InlineAsker.Rounds(first, asking))(read, unasked)._1
    val (correction, waits) = now.value
    Outcome(Some(correction), afresh = Some(CorrectionFiling(correction, now.reads, waits.map(ClusterWait(take.digest, _)))))
  }

  /** The families' questions what `read` waits on asks not tried yet, as `held` holds the memory's say, nor `asked`
   *  already: what an inline ask asks. */
  private def unasked(held: HeldAnswers, read: CorrectionKeys.Read, asked: Set[Question]): Set[Question] = {
    val waits = read.value._2
    waits.foreach(waiting => held.hold(waiting.collect { case family: Question.Family => HeldAnswers.Tried(family) }))
    CorrectionSource.unasked(waits, question => held(HeldAnswers.Tried(question))) -- asked
  }
}
