package services.identitystaging

import services.tmdb.QuestionMemory
import services.identity.measures.{ResolverDecision, WaitingOn}
import services.identity.staging.{StagedCluster, StagedFact, StagedQuestion}
import services.identity.vocabulary.Question

/** A staging-screen snapshot's ([[StagingSnapshots]]) cluster documents: one staging now, and one that stopped waiting. */
private[services] object StagedClusters {
  /** Where each outcome comes in a cluster's question list: the order of [[StagedQuestion.Outcomes]]. */
  private val OutcomeRank: Map[String, Int] = StagedQuestion.Outcomes.zipWithIndex.toMap

  /** A cluster staging since `since`, waiting on `waits`: its listings, take and questions as `reading` and `known`
   *  tell them. */
  def stagedOf(key: String, decision: ResolverDecision, reading: StagingReading, waits: WaitingOn, since: Long,
               known: Map[Question, QuestionMemory.Outcome]): StagedCluster = {
    val questions = waits.questions.toSeq.map(StagedQuestions.of(_, known)).sortBy(q => (OutcomeRank(q.outcome), q.kind, q.text))
    val shown     = reading.shown(decision.members)
    StagedCluster(key, reading.listings(shown), decision.members.size, reading.take(decision, shown), waits.modelGaps, waits.onTmdb,
      questions.take(StagingSnapshots.QuestionsShown), questions.size, questions.count(_.outcome != StagedQuestion.NotAttempted), since)
  }

  /** `staged` with the facts of its listings the projection did not read this time (a scoped one's, outside its scope)
   *  as `earlier`, the cluster the last publish staged, held them. */
  def withEarlierFacts(staged: StagedCluster, earlier: Option[StagedCluster]): StagedCluster = {
    val heldFacts = earlier.fold(Map.empty[(String, String), Seq[StagedFact]])(_.listings.map(l => (l.venue, l.rawTitle) -> l.facts).toMap)
    staged.copy(listings = staged.listings.map(l => if l.facts.nonEmpty then l else l.copy(facts = heldFacts.getOrElse((l.venue, l.rawTitle), Nil))))
  }

  /** A cluster that stopped waiting: its questions as the memory last tells them — answered, or left out. */
  def resolvedOf(was: StagedCluster, settled: Option[ResolverDecision], reading: StagingReading, now: Long,
                         known: Map[Question, QuestionMemory.Outcome]): StagedCluster = {
    val questions = was.questions.map(q => Question.parse(q.text).fold(q)(StagedQuestions.of(_, known)))
    was.copy(take = settled.fold(was.take)(d => reading.take(d, reading.shown(d.members))), questions = questions,
      attempted = was.attempted.max(questions.count(_.outcome != StagedQuestion.NotAttempted)),
      resolvedAt = Some(now), resolution = Some(if settled.isDefined then StagedCluster.Settled else StagedCluster.Regrouped))
  }
}
