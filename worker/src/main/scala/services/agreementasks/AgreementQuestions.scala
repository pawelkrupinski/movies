package services.agreementasks

import services.tmdb.{FamilyAnswerStore, QuestionMemory}
import java.time.Instant

import services.identity.*
import services.identity.vocabulary.VoterFamily
import services.identity.vocabulary.{CatalogueQuestion, PosterAnswers, Question, QuestionSystem}
import services.tasks.{Enqueued, Task, TaskQueue}
import services.tasktypes.TaskType
import tools.{CircuitOpenException, HttpStatusException, UnexpectedBodyException}

/**
 * The agreement's questions as QUEUE TASKS (`agreement.AgreementStage.wanted`): what the other film database families
 * have not answered yet for the clusters the model left unmatched, TMDB's `find` of an agreed IMDb id, a TMDB record to
 * read again for its release day, a poster to hash and a catalogue page or id — enqueued by the stage the moment it
 * meets them ([[AgreementQuestions.enqueue]]) as one task type ([[TaskType.AskQuestion]]) naming each by its id
 * ([[Question.id]]), and each asked on the task pool ([[AgreementAsker]]) with every other lookup's breaker and metrics.
 * A question its source failed to answer is remembered ([[QuestionMemory]]) and neither queued nor asked again until its
 * wait ends.
 */
object AgreementQuestions {
  private val QuestionsKey = "questions"
  /** Between the ids of a task's questions: a catalogue batch's are many, and no id holds a line break. */
  private val Separator    = "\n"

  /** How far behind every other task an agreement question is claimed: the pipeline's own work — scrapes, ratings, share
   *  cards — always first, the agreement's backlog on what the pool has spare (prod PL 2026-10-04: 5,864 questions queued
   *  at boot ahead of 36 scrape chunks, an hour's drain at the pool's pace). */
  val Behind: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(7, java.util.concurrent.TimeUnit.DAYS)

  /** Every agreement question among `questions` still due (`memory`: not inside the wait a failed ask left it) as an
   *  [[TaskType.AskQuestion]] task — one question each, catalogue ids a batch each ([[tasks]]) — its ids its payload and,
   *  after `agreement|`, its dedup key: one already queued is not queued again. Claimed after every other task
   *  ([[Behind]]; a listing the model's input gate holds asks its own at `claimAhead` 0, [[AgreementReadiness]]) and counted under the question's label ([[labelOf]]). What the enqueues came to: how many tasks
   *  were added, and how many the queue could not answer. `now` is the caller's one read of the clock for the enqueue. */
  def enqueue(queue: TaskQueue, questions: Set[Question], memory: QuestionMemory, now: Instant,
              metrics: AgreementQuestionMetrics = AgreementQuestionMetrics.Silent,
              claimAhead: scala.concurrent.duration.FiniteDuration = -Behind): Enqueued =
    tasks(memory.due(questions.filter(_.kind.system == QuestionSystem.Agreement), now)).foldLeft(Enqueued.Zero) { (sum, asked) =>
      val payload = payloadOf(asked)
      val key     = s"agreement|${payload(QuestionsKey)}"
      val queued  = queue.enqueue(TaskType.AskQuestion, key, payload, submittedAt = now, claimAhead = claimAhead)
      // an ask ahead of the agreement's own, its question already queued behind them: the queued task moved up to this
      // ask's place -- else it kept its place 7 days behind, and a listing the model's input gate held on it waited for an
      // idle queue (prod, 2026-11-06: held 1.6-2.8 h)
      raisedTo(queued, claimAhead, now).foreach(queue.raise(key, _))
      val result  = Enqueued.of(queued)
      asked.headOption.foreach(first => metrics.enqueued(labelOf(first), result.added > 0))
      sum + result
    }

  /** Where an ask `claimAhead` of the agreement's own moves the task its enqueue `queued`: up to its own place when the
   *  question was queued already (a duplicate) behind it; none for an ask claimed as far [[Behind]] as the queued one is,
   *  or for a task the enqueue added itself. */
  def raisedTo(queued: services.tasks.EnqueueResult, claimAhead: scala.concurrent.duration.FiniteDuration, now: Instant): Option[Instant] =
    Option.when(queued == services.tasks.EnqueueResult.Duplicate && claimAhead > -Behind)(now.minusMillis(claimAhead.toMillis))

  /** The payload of the [[TaskType.AskQuestion]] task asking `questions`: their ids. */
  def payloadOf(questions: Seq[Question]): Map[String, String] = Map(QuestionsKey -> questions.flatMap(_.id).mkString(Separator))

  /** The agreement questions among `questions` as the tasks that ask them, in the order they are queued: each family's
   *  questions, finds, records, posters, a source's catalogue ids [[AgreementCatalogueQuestions.Batch]] at a time (one
   *  SPARQL query), catalogue pages. */
  private[services] def tasks(questions: Set[Question]): Seq[Seq[Question]] = {
    def each[K](key: PartialFunction[Question, K])(using Ordering[K]): Seq[Seq[Question]] =
      questions.toSeq.collect { case question if key.isDefinedAt(question) => key(question) -> question }.sortBy(_._1).map(asked => Seq(asked._2))
    val ids = questions.toSeq.collect { case Question.Catalogue(CatalogueQuestion.Id(id)) => id }
    each { case Question.Family(family, question) => (family.ordinal, question) } ++
      each { case Question.Find(imdbId) => imdbId } ++
      each { case Question.Record(tmdbId) => tmdbId } ++
      each { case Question.Poster(poster) => PosterAnswers.idOf(poster) } ++
      ids.groupBy(_.source).toSeq.sortBy(_._1).flatMap { case (_, of) =>
        of.sortBy(_.id).grouped(AgreementCatalogueQuestions.Batch).map(_.map(id => Question.Catalogue(CatalogueQuestion.Id(id))))
      } ++
      each { case Question.Catalogue(CatalogueQuestion.Page(url)) => url }
  }

  /** The host a failed ask's request went to: the one its failure names (a status, a breaker that is open, a body that
   *  could not be read, the host breaker's mark on a timeout or a refused connection, [[tools.RequestedHost]]; through any
   *  wrapping), else `requested` (the host the asker itself knows it requested). Lower-cased, as the host breakers name
   *  it ([[HostRecovery]] releases a host's failures by that name). */
  def hostOf(failure: Throwable, requested: Option[String] = None): Option[String] = {
    def urlHost(url: String) = tools.UrlHost.of(url)
    def named(e: Throwable, depth: Int): Option[String] = e match {
      case status: HttpStatusException   => urlHost(status.url)
      case open: CircuitOpenException    => Some(open.host)
      case body: UnexpectedBodyException => urlHost(body.url)
      case other                         =>
        tools.RequestedHost.of(other).orElse(if (depth < 4) Option(other.getCause).flatMap(named(_, depth + 1)) else None)
    }
    Option(failure).flatMap(named(_, 0)).orElse(requested).map(_.toLowerCase(java.util.Locale.ROOT))
  }

  /** What a question is counted under ([[AgreementQuestionMetrics]]): its family's label, else its kind's. */
  def labelOf(question: Question): String = question match {
    case Question.Family(family, _) => family.label
    case Question.Find(_)           => AgreementQuestionMetrics.TmdbFind
    case Question.Record(_)         => AgreementQuestionMetrics.TmdbRecord
    case Question.Poster(_)         => AgreementQuestionMetrics.Poster
    case Question.Catalogue(_)      => AgreementQuestionMetrics.Catalogue
    case Question.Candidate(_) | Question.FilmRecord(_) | Question.Person(_) | Question.VenuePage(_) => question.kind.toString
  }

  /** The questions a task asks: an [[TaskType.AskQuestion]]'s by their ids, and a task of the four types before it by
   *  their payloads. */
  def questionsOf(task: Task): Seq[Question] = task.taskType match {
    case TaskType.AskQuestion        => task.payload.get(QuestionsKey).toSeq.flatMap(_.split(Separator)).flatMap(Question.parse)
    case _                           => Nil
  }

  /** The statuses that answer a question with nothing — a query the site refuses (Filmweb's 400 for an overlong title),
   *  a page that is not there — filed as such. */
  val NothingThere: Set[Int] = Set(400, 404, 410)

  /** `family`'s answer to `question` (`title|<text>`, `director|<name>`, `record|<id>`, `showing|<venue>`), asked of
   *  `source` and filed — saying whether the family answered or said there was nothing there. */
  def file(store: FamilyAnswerStore, family: VoterFamily, source: FamilySource, question: String): String =
    question.split("\\|", 2) match {
      case Array("title", text)    => filed(source.titled(text), Nil)(store.fileTitled(family, text, _))
      case Array("director", name) => filed(source.directedBy(name), Nil)(store.fileDirected(family, name, _))
      case Array("record", id)     => filed(source.record(id), None)(store.fileRecord(family, id, _))
      case Array("showing", venue) => filed(source.showing(venue), Nil)(store.fileShowing(family, venue, _))
      case _                       => throw new IllegalArgumentException(s"no such question: $question")
    }

  /** `read`'s answer filed by `store`, or `nothing` when the source says there is nothing there ([[NothingThere]]); which
   *  of the two it was is what is reported. */
  private def filed[A](read: => A, nothing: A)(store: A => Unit): String = {
    val (answer, outcome) =
      try (read, AgreementQuestionMetrics.Answered)
      catch { case e: HttpStatusException if NothingThere(e.code) => (nothing, AgreementQuestionMetrics.Nothing) }
    store(answer)
    outcome
  }
}
