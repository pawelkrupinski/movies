package services.lookupfill

import services.agreementasks.AgreementQuestions
import services.tmdb.QuestionMemory
import services.identity.*
import services.identity.measures.Film
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads, ProseWords, Question}

/**
 * The identity model's venue detail and nothing else: a listing's page as venue_pages holds it
 * ([[VenuePageDetails.of]]) — a gap until the page is read, re-asked when its read is announced. TMDB and IMDb are the store's ([[StoredTmdbLookups]], whose `details` this is).
 */
final class VenueDetailLookups(details: VenueDetails) extends IdentityLookups {
  def hasDetail(listing: Listing): Boolean                  = details.hasDetail(listing)
  def detail(listing: Listing): Answer[Option[DetailFacts]] = details.detail(listing)
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = Answer.Unknown
  def film(tmdbId: Int): Answer[Option[Film]] = Answer.Unknown
}

/**
 * The model's lookups answered from what it keeps first (`stored`: its normalized TMDB store and the
 * venues' enriched details), and only a TMDB or IMDb question the store has no answer to asked `live`
 * — through the fetch that files its answer into the store (`NormalizingHttpFetch`), then read back from
 * there. A live ask is the `live` path of `kinowo_worker_http_total`.
 *
 * THE BATCH ADAPTER (docs/design/resolver-answer-snapshot.md, plan step 2): a round of questions ([[fetch]]) is read
 * from the store in one batch per kind; its gaps are checked against the question memory at ONE instant, the clock read
 * once there; the gaps due are asked live side by side on `pool` (each filed as its question's, `reads`), read back from
 * the store in one batch, and those left unanswered remembered at that instant; a gap given up on reads `Failed`. The
 * decision that reads the snapshot it returns asks nothing, reads no clock and files nothing. A question asked alone is
 * read off the store, a gap a round of one.
 *
 * Eager for what is new, the rest the fill's (docs/design/identity-questions.md, step 3): a question asked
 * live and left unanswered is remembered (`asks`, the one [[QuestionMemory]]), and while it waits out
 * its backoff it is not asked live again — the model reads it as the gap it is, and the paced fill asks
 * it when it is due. A newly scraped film's questions, never asked, are asked at once.
 */
final class StoredFirstLookups(stored: IdentityLookups, live: IdentityLookups, clock: java.time.Clock, asks: LiveAsks = LiveAsks.Always,
                               reads: ObservationReads = ObservationReads.Untracked,
                               pool: Option[java.util.concurrent.ExecutorService] = None)
    extends ForwardingIdentityLookups(stored) {
  /** A page is never asked live, only read off venue_pages as its reader files it. */
  override def detail(listing: Listing): Answer[Option[DetailFacts]] =
    unlessGivenUp(Question.VenuePage(listing.key), stored.detail(listing))
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
    alone(Question.Candidate(query), stored.candidates(query))(_.search(query))
  override def film(tmdbId: Int): Answer[Option[Film]] = alone(Question.FilmRecord(tmdbId), stored.film(tmdbId))(_.record(tmdbId))
  /** The store's day of a record it holds — `Unknown` for one it holds dated by its year alone, which the agreement
   *  stage asks TMDB to read again (`agreement.AgreementStage.wanted`, its `Question.Record`s) — else the day of the record asked live. */
  override def releaseDay(tmdbId: Int): Answer[Option[java.time.LocalDate]] = film(tmdbId) match {
    case Answer.Known(_) if stored.film(tmdbId).isAnswered => stored.releaseDay(tmdbId)
    case answer                                         => answer.map(_.flatMap(_.released))
  }
  // a film's facts, cast and overview are one record, one question: asked through its record, then read off the store
  override def cast(tmdbId: Int): Answer[Option[Seq[String]]] =
    stored.cast(tmdbId).orElse(unlessGivenUp(Question.FilmRecord(tmdbId), { film(tmdbId); stored.cast(tmdbId) }))
  override def overview(tmdbId: Int): Answer[Option[ProseWords]] =
    stored.overview(tmdbId).orElse(unlessGivenUp(Question.FilmRecord(tmdbId), { film(tmdbId); stored.overview(tmdbId) }))

  override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    val fromStore = stored.fetch(questions)
    val gaps = questions.searches.filterNot(fromStore.searches(_).isAnswered).map(Question.Candidate(_)) ++
      questions.records.filterNot(fromStore.records(_).isAnswered).map(Question.FilmRecord(_))
    val read = if (gaps.isEmpty) fromStore else fromStore ++ askedLive(gaps)
    givenUpIn(questions, read)
  }

  /** `gaps` asked live where the memory says they are due, at one instant -- the clock's one read for the round, of their
   *  due check and of what they leave in the memory -- each answered as the store holds it once its ask filed it (the
   *  popularity to its bucket, as every later read of it), the live answer only where the store took none. */
  private def askedLive(gaps: Seq[Question]): AnswerSnapshot = {
    val now = clock.instant()
    val due = gaps.filter(asks.due(gaps.toSet, now))
    if (due.isEmpty) AnswerSnapshot.Empty else askedAt(due, now)
  }

  /** `due` asked live side by side, each answered as the store holds it once filed, and left unanswered remembered at `now`. */
  private def askedAt(due: Seq[Question], now: java.time.Instant): AnswerSnapshot = {
    val queries  = due.collect { case Question.Candidate(query) => query }
    val ids      = due.collect { case Question.FilmRecord(id) => id }
    val at       = reads.position()
    val searched = IdentityLookups.onPool(pool, queries)(query => reads.asking(Question.Candidate(query), at)(LiveAsks.read(live.candidates(query))))
    val recorded = IdentityLookups.onPool(pool, ids)(id => reads.asking(Question.FilmRecord(id), at)(LiveAsks.read(live.film(id))))
    val refiled  = stored.fetch(AnswerSource.Questions(searches = queries, records = ids)) // reread: each gap as the store holds it once its live ask filed it
    val read = refiled.copy(
      searches = refiled.searches.map { case (query, answer) => query -> answer.orElse(searched(query).answer) },
      records  = refiled.records.map { case (id, answer) => id -> answer.orElse(recorded(id).answer) })
    searched.foreach { case (query, asked) => remembered(Question.Candidate(query), read.searches(query), asked, now) }
    recorded.foreach { case (id, asked) => remembered(Question.FilmRecord(id), read.records(id), asked, now) }
    read
  }

  /** A gap asked live and left unanswered, remembered at `now`: a durable non-answer, or a read that failed -- against
   *  the host its read went to ([[LiveAsks.LiveRead.failedHost]]: an IMDb suggestion's is IMDb's), whose recovery
   *  releases it. */
  private def remembered(question: Question, answer: Answer[?], asked: LiveAsks.LiveRead[?], now: java.time.Instant): Unit =
    if (!answer.isAnswered) asks.unanswered(question, asked.failed, asked.failedHost, now)

  /** A question asked alone: the store's answer -- a replay's memo announced its round to the store's holding -- and on
   *  a gap, a round of one asked live. */
  private def alone[A](question: Question, fromStore: Answer[A])(in: AnswerSnapshot => Option[Answer[A]]): Answer[A] =
    unlessGivenUp(question, if (fromStore.isAnswered) fromStore else in(askedLive(Seq(question))).getOrElse(fromStore))

  /** `read`, each question still unanswered that the memory has GIVEN UP on (failed its kind's give-up count in a row)
   *  `Failed`: decided on as no evidence, never awaited (docs/design/identity-structural-fixes.md fix 4b; the owner,
   *  2026-10-31: a take is settled once every question is answered or given up on). Asked again on its backoff all the
   *  same. A venue's page is never asked here, only read off venue_pages as its reader files it: a gap given up on reads
   *  `Failed` (a replay's world is its recording; the memory keeps no page). */
  private def givenUpIn(questions: AnswerSource.Questions, read: AnswerSnapshot): AnswerSnapshot = {
    val pages = questions.pages.filter(listing => read.page(listing).flatten.contains(Answer.Unknown))
      .filter(listing => asks.givenUp(Question.VenuePage(listing.key))).map(AnswerSnapshot.Page.of)
    read.copy(
      searches = read.searches.map { case (query, answer) => query -> unlessGivenUp(Question.Candidate(query), answer) },
      records  = read.records.map { case (id, answer) => id -> unlessGivenUp(Question.FilmRecord(id), answer) },
      pages    = if (pages.isEmpty) read.pages else read.pages ++ pages.map(_ -> Answer.Failed))
  }

  private def unlessGivenUp[A](question: Question, answer: Answer[A]): Answer[A] =
    if (answer == Answer.Unknown && asks.givenUp(question)) Answer.Failed else answer
}

/** Which of the model's gaps it asks live, and what it remembers of those left unanswered. */
trait LiveAsks {
  /** Which of `questions` are asked live at `now` — never asked, or past their backoff? */
  def due(questions: Set[Question], now: java.time.Instant): Set[Question]
  /** `question` was asked live and left unanswered: a durable non-answer, or a read that `failed` — against `host`, when
   *  known. */
  def unanswered(question: Question, failed: Boolean, host: Option[String], now: java.time.Instant): Unit
  /** Has `question` been asked and given up on: its last asks failed its kind's give-up count in a row? Never for one
   *  never attempted. */
  def givenUp(question: Question): Boolean
}

object LiveAsks {

  /** Every gap asked live, nothing remembered: what the model did before step 3, and a replay's lookups. */
  val Always: LiveAsks = new LiveAsks {
    def due(questions: Set[Question], now: java.time.Instant): Set[Question]           = questions
    def unanswered(question: Question, failed: Boolean, host: Option[String], now: java.time.Instant): Unit = ()
    def givenUp(question: Question): Boolean = false
  }

  /** The one memory ([[QuestionMemory]]): one backoff for a gap, whoever asked it, given up on past its give-up count. */
  def remembered(memory: QuestionMemory): LiveAsks = remembered(memory, memory.failedPastGiveUp)

  /** [[remembered]], a gap given up on by `givenUp`: a replay's, whose world is its recording, at its first try. */
  def remembered(memory: QuestionMemory, givenUp: Question => Boolean): LiveAsks = {
    val settled = givenUp
    new LiveAsks {
      def due(questions: Set[Question], now: java.time.Instant): Set[Question] = memory.due(questions, now)
      def unanswered(question: Question, failed: Boolean, host: Option[String], now: java.time.Instant): Unit =
        if (failed) { memory.failed(Seq(question), now, host); () } else memory.unanswered(Seq(question), now)
      def givenUp(question: Question): Boolean = settled(question)
    }
  }

  private val failed      = ThreadLocal.withInitial[java.lang.Long](() => 0L)
  private val lastFailure = new ThreadLocal[Throwable]
  /** How many live reads failed on this thread (a 5xx, a timeout, a 429, an open breaker; not a 404): what tells a
   *  live ask's failure from TMDB's durable non-answer. */
  def failures: Long = failed.get

  /** `asked`, read on the live path (`tools.HttpPath.Live`) with each request's host noted
   *  ([[AgreementQuestions.hostsNoted]], as the agreement's asks note theirs): its answer, and whether a read on this
   *  thread failed meanwhile ([[failures]]) -- against the host this thread's latest failed read went to. */
  def read[A](asked: => A): LiveRead[A] = {
    val failedBefore       = failures
    val (answer, failedAt) = AgreementQuestions.hostsNoted(tools.HttpPath.within(tools.HttpPath.Live)(asked))
    val failed             = failures != failedBefore
    LiveRead(answer, failed, if (failed) failedAt(lastFailure.get) else None)
  }

  /** A live read's `answer`, whether it `failed`, and the host it failed against, when known. */
  final case class LiveRead[A](answer: A, failed: Boolean, failedHost: Option[String])

  /** `fetch`, its failed reads counted on the requesting thread ([[failures]]) and each request's host noted
   *  (`tools.RequestedHost`). */
  final class Counted(fetch: tools.HttpFetch) extends tools.ForwardingHttpFetch {
    protected def around[T](url: String)(call: tools.HttpFetch => T): T =
      try { tools.RequestedHost.note(LookupFillLiveFetch.hostOf(url)); call(fetch) }
      catch {
        case scala.util.control.NonFatal(e) if !tools.ReadOutcome.isAbsent(e) =>
          failed.set(failed.get + 1); lastFailure.set(e); throw e
      }
  }
}
