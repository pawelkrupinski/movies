package services.lookupfill

import models.TmdbId
import java.time.Instant

import services.agreementasks.AgreementQuestions
import services.tmdb.{QuestionMemory, QuestionPolicies}
import play.api.Logging
import services.identity.vocabulary.{Answer, AnswersChanged, Question}

/** What the paced live lookup fill ([[LookupFill]]) keeps of its questions, in the question memory: which of the model's
 *  gaps are due ([[due]]), what each ask of a round came to ([[asked]]), and, the round's asks done, what to remember of
 *  them ([[remember]]) and of each host's round ([[roundEnded]]). Its rules change with the memory's policies
 *  ([[QuestionPolicies]]), the fill's with its pacing and rate: a round's budget it reads only for what its asks came to. `fileAbsent` files a TMDB film's
 *  record absent, as a 404 is (`TmdbNormalizer.recordAbsent`): one whose reads keep failing while its host answers
 *  others. */
final class LookupFillLedger(memory: QuestionMemory, fileAbsent: TmdbId => Unit) extends Logging {
  /** Of the questions the identity model found unanswered, and the records it lacks, the ones due to be asked at `now`
   *  (the round's one read of the clock, as in [[remember]] and [[roundEnded]]). */
  def due(gaps: AnswersChanged, now: Instant): AnswersChanged = memory.due(gaps, now)

  /** What one ask of the round over `budget` came to, and the host a failed read went to. Asked and still unanswered —
   *  not deferred for want of budget — is remembered: a durable non-answer is asked again a day later, one whose read
   *  failed on a short backoff, marked against the host that read went to (an IMDb suggestion's is IMDb's), whose
   *  recovery releases it. */
  private def asked[A](budget: LookupFillBudget)(answer: => Answer[A]): (LookupFill.Asked, Option[String]) = {
    val (deferred, failed) = (budget.deferred.get(), budget.failed.get())
    // A read that failed wins over the deferrals its back-off then caused within the same question.
    if (answer.isAnswered) (LookupFill.Asked.Answered, None)
    else if (budget.failed.get() != failed)
      (LookupFill.Asked.Failed, budget.lastFailure.flatMap(read => AgreementQuestions.hostOf(read.failure, Some(read.host))))
    else if (budget.deferred.get() != deferred) (LookupFill.Asked.Settled, None)
    else (LookupFill.Asked.Unanswered, None)
  }

  /** Each of the `due` gaps asked of the round's `asker` in turn (the candidate queries, then the film records, each in order),
   *  with what its ask came to ([[asked]]). */
  def askDue(due: AnswersChanged, asker: LookupFillAsker, budget: LookupFillBudget): Seq[(Question, (LookupFill.Asked, Option[String]))] =
    due.queries.toSeq.sorted.map(q => Question.Candidate(q) -> asked(budget)(asker.lookups.candidates(q))) ++
      due.films.toSeq.sorted.map(id => Question.FilmRecord(id) -> asked(budget)(asker.lookups.film(id)))

  /** What the round's asks came to, into the question memory: the unanswered remembered, a run of failures ended by an
   *  answer, each failure marked against its host -- and a record whose reads keep failing filed absent. */
  def remember(outcomes: Seq[(Question, (LookupFill.Asked, Option[String]))], budget: LookupFillBudget, now: Instant): Unit = {
    val round = LookupFillLedger.Round.of(outcomes)
    memory.unanswered(round.unanswered, now)
    // an answer ends a run of failures: else a record that failed seven rounds, then answered, was given up on at its
    // next failed read a month on (QuestionPolicies.RecordGiveUpFailures counts failures IN A ROW)
    memory.answered(LookupFillLedger.failing(memory.outcomes(round.answered)), now)
    val failures = round.failedByHost.toSeq.flatMap((host, failed) => LookupFillLedger.counted(host, memory.failed(failed, now, host)))
    LookupFillLedger.givenUp(failures, budget.hosts).foreach { case (id, times) =>
      logger.error(s"identity lookup fill: film $id's record failed $times reads in a row; filed absent")
      fileAbsent(id)
    }
  }

  /** Each host's round over `budget`, on its own: one host down says nothing of another's health. */
  def roundEnded(budget: LookupFillBudget, now: Instant): Unit =
    budget.hosts.foreach { case (host, (answered, failed, deferred)) => memory.roundEnded(answered, failed, deferred, now, host) }
}

object LookupFillLedger {
  /** A round's asks sorted by what they came to: the questions still unanswered, those answered, and those whose read
   *  failed, by the host it went to. */
  final case class Round(unanswered: Seq[Question], answered: Set[Question], failedByHost: Map[Option[String], Seq[Question]])

  object Round {
    def of(outcomes: Seq[(Question, (LookupFill.Asked, Option[String]))]): Round = Round(
      outcomes.collect { case (question, (LookupFill.Asked.Unanswered, _)) => question },
      outcomes.collect { case (question, (LookupFill.Asked.Answered, _)) => question }.toSet,
      outcomes.collect { case (question, (LookupFill.Asked.Failed, host)) => (question, host) }.groupMap(_._2)(_._1))
  }

  /** Of the questions' remembered outcomes, those of a run of failures. */
  def failing(outcomes: Map[Question, QuestionMemory.Outcome]): Seq[Question] =
    outcomes.collect { case (question, QuestionMemory.Outcome.Failed(_, _, _)) => question }.toSeq

  /** Each question failed at `host` with its failures in a row. */
  def counted(host: Option[String], failures: Map[Question, Int]): Seq[(Question, Option[String], Int)] =
    failures.toSeq.map((question, times) => (question, host, times))

  /** The films whose record read keeps failing (`failures`: each question, its host and its failures in a row) while its
   *  host answers others (`hosts`: each host's answered, failed and deferred this round), with their failures: filed
   *  absent, as a 404 is, never pending for good. One host down says nothing of another's health. */
  def givenUp(failures: Seq[(Question, Option[String], Int)], hosts: Map[String, (Int, Int, Int)]): Seq[(TmdbId, Int)] = {
    val answering = hosts.collect { case (host, (answered, _, _)) if answered > 0 => host }.toSet
    failures.collect {
      case (Question.FilmRecord(id), host, times)
          if times >= QuestionPolicies.RecordGiveUpFailures && answering(host.getOrElse(QuestionMemory.TmdbHost)) => (id, times)
    }
  }
}
