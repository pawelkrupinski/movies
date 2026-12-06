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

  override def detail(listing: Listing): Answer[Option[DetailFacts]] = oneByOne(inner.detail(listing))
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]]  = oneByOne(inner.candidates(query))
  override def film(tmdbId: Int): Answer[Option[Film]]              = oneByOne(inner.film(tmdbId))
  /** What the last batch or take-up read, as [[BatchReads]] counts it: the asks that reached `inner` -- a batch's
   *  `BatchAnswers` asks each question once, so a repeat or a second version is one it read outside the batch. */
  def lastBatchReads: BatchReads.Counts = batchReads.last
  /** `body` as one batch, handed these lookups as the batch reads them: every read through them counted to it. */
  override def inBatch[A](body: IdentityLookups => A): A = batchReads.inBatch(reading => body(new Counted(reading)))
  override def released(asked: Iterable[CandidateQuery], records: Iterable[Int], pages: Iterable[models.ListingKey]): Unit = {
    asked.foreach(query => reads.forget(Question.Candidate(query)))
    records.foreach(id => reads.forget(Question.FilmRecord(id)))
    pages.foreach(key => reads.forget(Question.VenuePage(key)))
  }

  override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    val read = fetching(inner.fetch(questions))
    fetchedAsks.addAndGet((questions.pages.size + questions.searches.size + questions.records.size).toLong)
    read
  }

  /** These lookups as one batch reads them (or one resolve of it, [[inResolve]]): each search, record and venue page
   *  read through them counted to `reading` -- what a round served as `served`. Every other question (the hasDetail
   *  check, the cast and overview the agreement stage reads, the release day, how the source numbers its films) is
   *  forwarded uncounted. */
  private final class Counted(reading: BatchReads.Reading) extends ForwardingIdentityLookups(TrackedLookups.this) {
    override def detail(listing: Listing): Answer[Option[DetailFacts]] =
      counted(Question.VenuePage(listing.key), TrackedLookups.this.detail(listing), served = false)
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
      counted(Question.Candidate(query), TrackedLookups.this.candidates(query), served = false)
    override def film(tmdbId: Int): Answer[Option[Film]] =
      counted(Question.FilmRecord(tmdbId), TrackedLookups.this.film(tmdbId), served = false)
    override def inResolve[A](body: IdentityLookups => A): A = body(new Counted(reading.inResolve))
    override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
      val read = TrackedLookups.this.fetch(questions)
      read.searches.foreach { case (query, answer) => reading.read(Question.Candidate(query), answer, served = true) }
      read.records.foreach { case (id, answer) => reading.read(Question.FilmRecord(id), answer, served = true) }
      questions.pages.foreach(listing => read.page(listing).flatten.foreach(answer => reading.read(Question.VenuePage(listing.key), answer, served = true)))
      read
    }
    private def counted[A](question: => Question, answer: Answer[A], served: Boolean): Answer[A] = {
      reading.read(question, answer, served)
      answer
    }
  }
}
