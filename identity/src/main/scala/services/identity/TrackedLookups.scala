package services.identity

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads, Question}

/** `inner`, every read counted to the batch's reads ([[BatchReads]]) and timed for the take-up's log line, and a
 *  question no listing asks any more forgotten by `reads`. What a question reads is named by the source that reads it
 *  (the batch adapter's store, `StoredTmdbLookups.fetch`, a question asked alone a round of one); a round's batching,
 *  live asks and filing are `inner`'s own, whole (`StoredFirstLookups`).
 *
 *  It holds no answer across asks: one model batch's answers are its [[BatchAnswers]]', which every reader of the
 *  batch shares on every thread and which asks each question once -- so two regions never ask one question at once
 *  (bd250e9980: two asks of one question at once dropped each other's keys, its reading ([[ObservationReads.reading]]) forgetting
 *  what the question read before, and a change to one woke nothing). */
final class TrackedLookups(inner: IdentityLookups, reads: ObservationReads,
                           batchReads: BatchReads = BatchReads.Off) extends ForwardingIdentityLookups(inner) {
  // Where a model's reading goes: questions read in rounds and asked one by one, and the wall time of each -- what a
  // take-up's log line reports.
  private val fetchedAsks = new java.util.concurrent.atomic.AtomicLong()
  private val fetching    = tools.Stopwatch.total()
  private val oneByOne    = tools.Stopwatch.total()
  def render: String =
    f"reads: ${fetchedAsks.get} fetched in ${fetching.seconds}%.1fs, ${oneByOne.count} one by one in ${oneByOne.seconds}%.1fs"

  // Every other question (the hasDetail check, the cast and overview the agreement stage reads, the release day, how the
  // source numbers its films) is forwarded uncounted.
  override def detail(listing: Listing): Answer[Option[DetailFacts]] =
    counted(Question.VenuePage(listing.key), oneByOne(inner.detail(listing)), fetched = false)
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
    counted(Question.Candidate(query), oneByOne(inner.candidates(query)), fetched = false)
  override def film(tmdbId: Int): Answer[Option[Film]] =
    counted(Question.FilmRecord(tmdbId), oneByOne(inner.film(tmdbId)), fetched = false)
  /** What the last batch or take-up read, as [[BatchReads]] counts it: the asks that reached `inner` -- a batch's
   *  `BatchAnswers` asks each question once, so a repeat or a second version is one it read outside the batch. */
  def lastBatchReads: BatchReads.Counts = batchReads.last
  override def inBatch[A](body: => A): A   = batchReads.inBatch(inner.inBatch(body))
  override def inResolve[A](body: => A): A = batchReads.inResolve(inner.inResolve(body))
  /** `answer`, given to the batch's read count ([[BatchReads]]) as what this thread read of `question`. */
  private def counted[A](question: => Question, answer: Answer[A], fetched: Boolean): Answer[A] = {
    batchReads.read(question, answer, fetched)
    answer
  }
  override def released(asked: Iterable[CandidateQuery], records: Iterable[Int], pages: Iterable[models.ListingKey]): Unit = {
    asked.foreach(query => reads.forget(Question.Candidate(query)))
    records.foreach(id => reads.forget(Question.FilmRecord(id)))
    pages.foreach(key => reads.forget(Question.VenuePage(key)))
  }

  override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    val read = fetching(inner.fetch(questions))
    fetchedAsks.addAndGet((questions.pages.size + questions.searches.size + questions.records.size).toLong)
    servedFrom(questions, read)
    read
  }

  /** What a round served, counted to the batch's reads ([[BatchReads]]) on the fetching thread, which is the batch's: the
   *  round's own threads are no batch's. */
  private def servedFrom(questions: AnswerSource.Questions, read: AnswerSnapshot): Unit = {
    read.searches.foreach { case (query, answer) => batchReads.read(Question.Candidate(query), answer, served = true) }
    read.records.foreach { case (id, answer) => batchReads.read(Question.FilmRecord(id), answer, served = true) }
    questions.pages.foreach(listing => read.page(listing).flatten.foreach(answer => batchReads.read(Question.VenuePage(listing.key), answer, served = true)))
  }
}
