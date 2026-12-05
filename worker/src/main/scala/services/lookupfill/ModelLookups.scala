package services.lookupfill

import services.agreementasks.AgreementQuestions
import services.tmdb.QuestionMemory
import services.identity.*
import services.identity.measures.Film
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ProseWords, Question}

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
 * there. So a take-up reads the store in batches instead of asking every question again; venue details
 * are never fetched here, only waited for. A live ask is the `live` path of `kinowo_worker_http_total`.
 *
 * Eager for what is new, the rest the fill's (docs/design/identity-questions.md, step 3): a question asked
 * live and left unanswered is remembered (`asks`, the one [[QuestionMemory]]), and while it waits out
 * its backoff it is not asked live again — the model reads it as the gap it is, and the paced fill asks
 * it when it is due. A newly scraped film's questions, never asked, are asked at once.
 */
final class StoredFirstLookups(stored: IdentityLookups, live: IdentityLookups, clock: java.time.Clock, asks: LiveAsks = LiveAsks.Always)
    extends ForwardingIdentityLookups(stored) {
  /** A venue's page is never asked here, only read off venue_pages as its reader files it: a gap given up on reads
   *  `Failed` (a replay's world is its recording; the memory keeps no page). */
  override def detail(listing: Listing): Answer[Option[DetailFacts]] =
    unlessGivenUp(Question.VenuePage(listing.key), stored.detail(listing))
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
    storedFirst(Question.Candidate(query), stored.candidates(query), live.candidates(query))
  override def film(tmdbId: Int): Answer[Option[Film]] =
    storedFirst(Question.FilmRecord(tmdbId), stored.film(tmdbId), live.film(tmdbId))
  /** The store's day of a record it holds — `Unknown` for one it holds dated by its year alone, which the agreement
   *  stage asks TMDB to read again (`agreement.AgreementStage.wanted`, its `Question.Record`s) — else the day of the record asked live. */
  override def releaseDay(tmdbId: Int): Answer[Option[java.time.LocalDate]] = film(tmdbId) match {
    case Answer.Known(_) if stored.film(tmdbId).isAnswered => stored.releaseDay(tmdbId)
    case answer                                         => answer.map(_.flatMap(_.released))
  }
  // a film's facts, cast and overview are one record: one question
  override def cast(tmdbId: Int): Answer[Option[Seq[String]]] =
    storedFirst(Question.FilmRecord(tmdbId), stored.cast(tmdbId), live.cast(tmdbId))
  override def overview(tmdbId: Int): Answer[Option[ProseWords]] =
    storedFirst(Question.FilmRecord(tmdbId), stored.overview(tmdbId), live.overview(tmdbId))

  /** The store's answer; on a gap, the live one -- read back from the store it was just filed into, so the question
   *  answers as the store holds it (popularity to its bucket), as every later ask of it will: answered as TMDB stated
   *  it, a take-up decided on one input and its next drain on another. The live answer only when the store took none.
   *  A gap still in its backoff is not asked; one asked and left unanswered is remembered, failed or not — a failure
   *  against the host its read went to ([[LiveAsks.LiveRead.failedHost]]: an IMDb suggestion's is IMDb's), whose recovery releases it. */
  private def storedFirst[A](question: Question, fromStore: => Answer[A], asked: => Answer[A]): Answer[A] =
    unlessGivenUp(question, fromStore.orElse {
      val now = clock.instant() // the one instant of this question's due check and of what it leaves in the memory
      if (!asks.due(question, now)) Answer.Unknown
      else {
        val live   = LiveAsks.read(asked)
        val answer = fromStore.orElse(live.answer)
        if (!answer.isAnswered) {
          val failed = live.failed
          asks.unanswered(question, failed, if (failed) live.failedHost else None, now)
        }
        answer
      }
    })

  /** A question still unanswered that the memory has GIVEN UP on (failed its kind's give-up count in a row): `Failed`,
   *  decided on as no evidence, never awaited (docs/design/identity-structural-fixes.md fix 4b; the owner, 2026-10-31: a
   *  take is settled once every question is answered or given up on). Asked again on its backoff all the same. */
  private def unlessGivenUp[A](question: Question, answer: Answer[A]): Answer[A] =
    if (answer == Answer.Unknown && asks.givenUp(question)) Answer.Failed else answer
}

/** Which of the model's gaps it asks live, and what it remembers of those left unanswered. */
trait LiveAsks {
  /** Is `question` asked live at `now` — never asked, or past its backoff? */
  def due(question: Question, now: java.time.Instant): Boolean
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
    def due(question: Question, now: java.time.Instant): Boolean                       = true
    def unanswered(question: Question, failed: Boolean, host: Option[String], now: java.time.Instant): Unit = ()
    def givenUp(question: Question): Boolean = false
  }

  /** The one memory ([[QuestionMemory]]): one backoff for a gap, whoever asked it, given up on past its give-up count. */
  def remembered(memory: QuestionMemory): LiveAsks = remembered(memory, memory.failedPastGiveUp)

  /** [[remembered]], a gap given up on by `givenUp`: a replay's, whose world is its recording, at its first try. */
  def remembered(memory: QuestionMemory, givenUp: Question => Boolean): LiveAsks = {
    val settled = givenUp
    new LiveAsks {
      def due(question: Question, now: java.time.Instant): Boolean = memory.due(Set(question), now).nonEmpty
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
   *  ([[AgreementQuestions.hostsNoted]], as the agreement's asks note theirs). */
  def read[A](asked: => A): LiveRead[A] = {
    val failedBefore       = failures
    val (answer, failedAt) = AgreementQuestions.hostsNoted(tools.HttpPath.within(tools.HttpPath.Live)(asked))
    new LiveRead(answer, failedBefore, failedAt)
  }

  /** A live read's `answer`, and whether a read on this thread failed since it began ([[failures]]) -- against the host
   *  this thread's latest failed read went to (`failedAt` it) -- as the thread stands when asked. */
  final class LiveRead[A](val answer: A, failedBefore: Long, failedAt: Throwable => Option[String]) {
    def failed: Boolean            = failures != failedBefore
    def failedHost: Option[String] = failedAt(lastFailure.get)
  }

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
