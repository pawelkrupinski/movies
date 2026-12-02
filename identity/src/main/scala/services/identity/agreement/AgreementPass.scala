package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.ResolverDecision
import services.identity.vocabulary.{PosterAnswers, PosterQuestion, Question}

/** One apply at the families' `version` (its answers one version of each: [[AgreementEvidence.answers]]): where its takes and corrections note what they wait on (`asked`: the families'
 *  questions, the IMDb ids TMDB was not asked about, the posters, the catalogue questions and the records to read again
 *  for their day) with the verdicts it moved, the clusters and model takes it read, and its cost. `startedAt`: when it
 *  began, read once ([[AgreementStage]]'s clock): what a new cluster's inline ask is timed by. */
private[agreement] final class AgreementPass(val version: Long, corrections: Int, backfills: Int = Int.MaxValue, val startedAt: Long = 0L) {
  val asked        = mutable.Set.empty[Question]
  /** The posters the model takes' corrections wait on: handed to the queue a few at a time ([[wanted]]). */
  val correctionPosters = mutable.Set.empty[PosterQuestion]
  /** A model take's correction waits on `wait`'s questions: its posters among the [[correctionPosters]], the rest [[asked]]. */
  def waitedOn(wait: StageWaits.ClusterWait): Unit = wait.gaps.foreach {
    case Question.Poster(poster) => correctionPosters += poster
    case question                => asked += question
  }
  val moved        = mutable.ArrayBuffer.empty[StoredVerdict]
  /** The clusters read, by id, and the model takes read against the evidence, by their correction's id. */
  val seen         = mutable.Set.empty[String]
  val correcting   = mutable.Set.empty[String]
  /** The shapes (listings' digests) of the clusters read. */
  val shapes       = mutable.Set.empty[Long]
  /** The new clusters whose families this apply asked inline ([[AgreementStage.askNow]]), with when and what. */
  val inline       = mutable.Map.empty[String, (Long, Set[Question])]
  /** Each decision's cluster key ([[ClusterKeys.assign]]), and the keys a merge absorbed, with the survivor's. */
  val keys         = new java.util.IdentityHashMap[ResolverDecision, String]()
  val merged       = mutable.ArrayBuffer.empty[(String, String)]
  /** What the apply's full validation of the kept verdicts came to ([[AgreementStage.FullValidationEvery]]). */
  var validated    = services.identity.vocabulary.Memo.Validation.None
  private var cleanHits = 0
  private var validateAt, validateUntil = 0
  /** A full validation of the clean verdicts this apply meets from the `from`th, `budget` of them. */
  def validateFrom(from: Int, budget: Int): Unit = { validateAt = from; validateUntil = from + budget }
  /** Is the next clean verdict met one the apply's full validation reads again? Asking counts none met: [[cleanMet]] does. */
  def validatesNext: Boolean = cleanHits >= validateAt && cleanHits < validateUntil
  /** One clean verdict met ([[validatesNext]]). */
  def cleanMet(): Unit = cleanHits += 1
  /** How many clusters the resolver was asked about again — the apply's cost — and how many agreed films a poster vetoed. */
  var resolves     = 0
  var posterVetoed = 0
  /** How long each previous take that stopped standing this apply stood ([[StandingTakes]]): its answers in, or its bound. */
  val holdsEnded   = mutable.ArrayBuffer.empty[Double]
  val holdsBounded = mutable.ArrayBuffer.empty[Double]
  private val freshReads    = new AgreementPass.Budget(corrections)
  private val backfillReads = new AgreementPass.Budget(backfills)
  /** May one more model take be read afresh ([[CorrectionsPerApply]])? Each asking spends one of the budget. */
  def fresh(): Boolean = freshReads.spend()
  /** Would [[fresh]] grant one now? Asking spends none. */
  def freshLeft: Boolean = freshReads.left
  /** The clusters whose verdict decided under other rules this apply decided again, by id. */
  val backfilled = mutable.Set.empty[String]
  /** May one more verdict decided under other rules be decided again ([[BackfillPerApply]])? Each asking spends one. */
  def backfill(): Boolean = backfillReads.spend()
  /** Would [[backfill]] grant one now? Asking spends none. */
  def backfillLeft: Boolean = backfillReads.left
  /** Did a take or a verdict go unread for want of budget: asked once the budget was spent? */
  def spent: Boolean = freshReads.overdrawn || backfillReads.overdrawn
  /** What the apply met unanswered: the corrections' posters only `postersAtOnce` at a time, the backfill of every
   *  take's posters draining behind every other task — those not `tried` yet first, so posters that keep failing hold
   *  no slot another poster could use. A poster any take asks AGAIN — `tried` already: its hashes stale, its cap raised
   *  since, a failure retried — waits on none (the settle rule reads what is filed) and drains with them: a renewal of
   *  thousands at once (a cap raised, 2026-11-11: ~8.7k films over the five countries) spread over applies, never one
   *  burst on the queue. */
  def wanted(postersAtOnce: Int, tried: Question => Boolean): Set[Question] = {
    val (renewed, rest) = asked.partition { case question @ Question.Poster(_) => tried(question); case _ => false }
    val draining = correctionPosters ++ renewed.iterator.collect { case Question.Poster(poster) => poster }
    val capped = if (draining.sizeIs <= postersAtOnce) draining
      else draining.toSeq.sortBy(poster => (tried(Question.Poster(poster)), PosterAnswers.idOf(poster))).take(postersAtOnce)
    rest.toSet ++ capped.iterator.map(Question.Poster(_))
  }
}

private[agreement] object AgreementPass {
  /** One apply's allowance of some costly read: each [[spend]] asks for one, granted while any is left; [[overdrawn]] once
   *  one was asked for past it — a read left for a later apply. */
  final class Budget(allowance: Int) {
    private var remaining = allowance
    def spend(): Boolean = { val granted = left; remaining -= 1; granted }
    /** Is any left: would [[spend]] grant one? */
    def left: Boolean = remaining > 0
    def overdrawn: Boolean = remaining < 0
  }
}
