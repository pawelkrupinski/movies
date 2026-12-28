package services.tmdb

import models.{TmdbId, TmdbPersonId}
import java.time.Instant

import play.api.Logging
import services.identity.*
import services.identity.measures.ResolverDecision
import services.identity.vocabulary.{CandidateQuery, Question}

/**
 * Which of the model's answers to ask again because they have aged, at the ages [[QuestionPolicies]] sets, for the
 * lookup fill to ask after its gaps, in this order:
 *
 *  1. its questions: the one staleness TMDB's change lists cannot report, a brand-new film a stored search or director
 *     walk should now return. A question the model has not settled (a family with no film, or one below
 *     [[QuestionPolicies.Settled]]) is due [[QuestionPolicies.UnsettledAge]] after it was last asked, every other one
 *     [[QuestionPolicies.SettledAge]] after — so a new film reaches every stored search within a week, and the searches
 *     still deciding nothing within a day. Oldest first; a question the store does not hold is a gap, the fill's own.
 *  2. the film records and people the model reads that TMDB last gave longer ago than [[QuestionPolicies.ModelRecordAge]],
 *     at most [[QuestionRenewals.PerRound]] a round, oldest first. Records and people are otherwise renewed only when
 *     TMDB's changes name them (`TmdbChangesSweep`), and an edit the feed never showed — older than its 14 days of
 *     history when the sweep was behind longer, or one it read as irrelevant — left the record as it was for good
 *     (docs/design/identity-questions.md, "an age backstop"). The store is scanned at most every
 *     [[QuestionRenewals.ScanEvery]], and only while the model is taken up (`liveKeys`): an answer it no longer reads is
 *     the store sweep's, not asked again. One fetched again is re-stamped by the store, so the next scan does not name
 *     it; one that failed is named again by the next. A round's share is taken off what is pending whether or not the
 *     round's allowance reaches it.
 *
 * `questions`: each family's questions, and whether every decision in it is settled ([[QuestionRenewals.of]]).
 */
final class QuestionRenewals(store: TmdbStore, documents: TmdbDocumentRetention, language: String,
                             questions: Long => Seq[(Set[CandidateQuery], Boolean)], liveKeys: Long => Option[Set[String]],
                             perRound: Int = QuestionRenewals.PerRound)
    extends Logging {
  import QuestionRenewals.*

  // Read and written by the fill round alone (`LookupFill`'s one round at a time, its `running` flag), so no lock is
  // held across the store scan; one immutable value in an atomic reference because consecutive rounds may run on
  // different threads of its pool.
  private val backlog = new java.util.concurrent.atomic.AtomicReference(Backlog(Vector.empty, None))

  /** What this round should ask again at `now` (the round's one read of the clock): the aged questions, then the round's
   *  share of aged records and people. A scan of the records that throws is tried again the next round, the questions
   *  still asked. */
  def due(at: Instant): Seq[Question] = {
    val now     = at.toEpochMilli
    val queries = aged(questions(now), now)
    val records =
      try agedRecords(now)
      catch {
        case scala.util.control.NonFatal(e) =>
          logger.error("identity lookup fill: no records or people fetched again for their age, this round", e); Nil
      }
    queries.map(Question.Candidate(_)) ++ records
  }

  private def aged(families: Seq[(Set[CandidateQuery], Boolean)], now: Long): Seq[CandidateQuery] = {
    val settledOf = QuestionRenewals.settledOf(families)
    val ids  = settledOf.keys.map(q => q -> TmdbStore.questionId(language, q)).toMap
    val held = store.get(TmdbKind.Query, ids.values.toSeq)
    // A held answer with no fetch stamp counts as fetched at the epoch: the oldest.
    val fetchedAt = ids.flatMap { case (query, id) => held.get(id).map(doc => query -> TmdbStore.fetchedAt(doc).getOrElse(0L)) }
    QuestionRenewals.agedBy(settledOf, fetchedAt, now)
  }

  private def agedRecords(now: Long): Seq[Question] = {
    val held = backlog.get()
    val due  = if held.scanDue(now) then scanned(now) else held
    val (taken, left) = due.pending.splitAt(perRound)
    backlog.set(due.copy(pending = left))
    taken
  }

  private def scanned(now: Long): Backlog = {
    val found = Backlog(scan(now), Some(now))
    if found.pending.nonEmpty then
      logger.info(s"TMDB age backstop: ${found.pending.size} records and people the model reads unfetched for ${QuestionPolicies.ModelRecordAge.toDays}d")
    found
  }

  private def scan(now: Long): Vector[Question] = liveKeys(now).fold(Vector.empty[Question]) { live =>
    val cutoff = now - QuestionPolicies.ModelRecordAge.toMillis
    QuestionRenewals.renewable(live, documents.fetchedBefore(TmdbKind.Film, cutoff), documents.fetchedBefore(TmdbKind.Person, cutoff))
  }
}

object QuestionRenewals {
  /** The records and people still to ask again, and when the store was last scanned for them. */
  private final case class Backlog(pending: Vector[Question], scannedAt: Option[Long]) {
    /** Nothing left to ask and the last scan old enough: the store is scanned again. */
    def scanDue(now: Long): Boolean = pending.isEmpty && scannedAt.forall(now - _ >= ScanEvery.toMillis)
  }

  /** The most records and people asked again in one round: a first scan's backlog drains over the day's rounds (48 at
   *  the fill's 30 min), not in one burst. */
  val PerRound: Int = 50
  /** How often the store is scanned for records and people that have aged, at most. */
  val ScanEvery: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(6, java.util.concurrent.TimeUnit.HOURS)

  /** The records (`films`) and people the model reads (`live`), each held past its age (id and stamp, as the store scans
   *  them), oldest first. */
  def renewable(live: Set[String], films: Seq[(String, Long)], people: Seq[(String, Long)]): Vector[Question] = {
    def aged(kind: TmdbKind, held: Seq[(String, Long)])(of: Int => Question) = held.collect {
      case (id, at) if live.contains(TmdbStore.keyOf(kind, id)) && id.toIntOption.isDefined => at -> of(id.toInt)
    }
    (aged(TmdbKind.Film, films)(id => Question.FilmRecord(TmdbId(id))) ++ aged(TmdbKind.Person, people)(id => Question.Person(TmdbPersonId(id)))).sortBy(_._1).map(_._2).toVector
  }

  /** Each query's settledness: a question of any unsettled family is unsettled. */
  def settledOf(families: Seq[(Set[CandidateQuery], Boolean)]): Map[CandidateQuery, Boolean] =
    families.flatMap { case (qs, settled) => qs.map(_ -> settled) }.groupMapReduce(_._1)(_._2)(_ && _)

  /** The queries held past their kind's age (settled ones live longer), oldest first. `fetchedAt`: when each held
   *  answer was fetched; a query with none held is not renewed. */
  def agedBy(settledOf: Map[CandidateQuery, Boolean], fetchedAt: Map[CandidateQuery, Long], now: Long): Seq[CandidateQuery] =
    settledOf.toSeq.flatMap { case (query, settled) =>
      val age = if settled then QuestionPolicies.SettledAge else QuestionPolicies.UnsettledAge
      fetchedAt.get(query).filter(at => at < now - age.toMillis).map(query -> _)
    }.sortBy { case (query, at) => (at, query.sortKey) }.map(_._1)

  /** Each family's questions, and whether every decision in it is settled. */
  def of(families: Iterable[(Set[CandidateQuery], Seq[ResolverDecision])]): Seq[(Set[CandidateQuery], Boolean)] =
    families.map { case (queries, decisions) =>
      queries -> decisions.forall(d => d.film.isDefined && d.confidence >= QuestionPolicies.Settled)
    }.toSeq
}
