package services.identity

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads, Question}

/** `inner`, each question it answers named to `reads` while it is asked. With a `pool`, a [[fetch]] asks a round's
 *  questions in parallel -- each a store round-trip, so a model taking up a corpus is network-bound, not CPU-bound --
 *  after announcing them to `inner` ([[IdentityLookups.prefetch]]: a store that can read a round's documents in a few
 *  batches does); a fetch's answers are its snapshot's, nothing is held for asks that follow.
 *
 *  It holds no answer across asks: one model batch's answers are its [[BatchAnswers]]', which every reader of the
 *  batch shares on every thread and which asks each question once -- so two regions never ask one question at once
 *  (bd250e9980: two asks of one question at once dropped each other's keys, [[ObservationReads.asking]] forgetting
 *  what the question read before, and a change to one woke nothing). `inner` is handed one prefetch at a time: a store
 *  holds what a prefetch read until [[IdentityLookups.prefetchAnswered]], and a second one released it under the
 *  first (worker-uk 2026-11-16, KINOWO-35). */
final class TrackedLookups(inner: IdentityLookups, reads: ObservationReads,
                           pool: Option[java.util.concurrent.ExecutorService] = None,
                           batchReads: BatchReads = BatchReads.Off) extends ForwardingIdentityLookups(inner) {
  // `inner` is handed one round at a time: its prefetch's holding is one value, which a second round's prefetch or release
  // replaces under the first's asks (each then read from the store one by one). A single-writer queue, no lock: a region
  // whose round is queued waits on its own round's result, and the round runs, store reads and all, on the thread draining.
  private val rounds = new tools.concurrent.SerialRunner

  // Where a model's reading goes: asks made in a fetch's parallel rounds, asks made one by one, and the wall
  // time of each kind -- what a take-up's log line reports.
  private val fetchedAsks = new java.util.concurrent.atomic.AtomicLong()
  private val fetching    = tools.Stopwatch.total()
  private val oneByOne    = tools.Stopwatch.total()
  // Each round asks ONE kind (queries, then records, then detail pages), so a round's asks and wall time are that
  // kind's; the inner store's batched loads that open each round are timed beside them.
  private val asksOf    = IdentityLookups.Kinds.All.map(_ -> new java.util.concurrent.atomic.AtomicLong()).toMap
  private val phaseOf   = IdentityLookups.Kinds.All.map(_ -> tools.Stopwatch.total()).toMap
  private val batchesOf = tools.Stopwatch.total()
  def render: String =
    f"reads: ${fetchedAsks.get} fetched in ${fetching.seconds}%.1fs, " +
      f"${oneByOne.count} one by one in ${oneByOne.seconds}%.1fs; " +
      IdentityLookups.Kinds.All.map(kind => f"$kind ${asksOf(kind).get} in ${phaseOf(kind).seconds}%.1fs").mkString(", ") +
      f", store batches ${batchesOf.count} in ${batchesOf.seconds}%.1fs"

  private def askQuery(query: CandidateQuery) = reads.asking(Question.Candidate(query))(inner.candidates(query))
  private def askFilm(id: Int)                = reads.asking(Question.FilmRecord(id))(inner.film(id))
  private def askDetail(listing: Listing)     = reads.asking(Question.VenuePage(listing.key))(inner.detail(listing))
  // A fetch's asks, each read from the feed's position `at` its round began at: what the round's batched store read
  // (`inner`'s prefetch) holds was read after it, so a change announced since wakes the question though its ask came
  // later -- read from its own ask's position, a filing between the batched read and the ask was never read and woke none
  private def askQuery(at: Long)(query: CandidateQuery) = reads.asking(Question.Candidate(query), at)(inner.candidates(query))
  private def askFilm(at: Long)(id: Int)                = reads.asking(Question.FilmRecord(id), at)(inner.film(id))
  private def askDetail(at: Long)(listing: Listing)     = reads.asking(Question.VenuePage(listing.key), at)(inner.detail(listing))

  // Every other question (the hasDetail check, the cast and overview the agreement stage reads, the release day, how the
  // source numbers its films) is forwarded untracked: no read of the model's is tracked by it.
  override def detail(listing: Listing): Answer[Option[DetailFacts]] =
    counted(Question.VenuePage(listing.key), oneByOne(askDetail(listing)), fetched = false)
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
    counted(Question.Candidate(query), oneByOne(askQuery(query)), fetched = false)
  override def film(tmdbId: Int): Answer[Option[Film]] =
    counted(Question.FilmRecord(tmdbId), oneByOne(askFilm(tmdbId)), fetched = false)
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
  /** Nothing to announce: a [[fetch]] announces its round to `inner` itself, and asks follow at once. */
  override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[Int], details: Iterable[Listing]): Unit = ()
  override def prefetchAnswered(): Unit = ()

  override def released(asked: Iterable[CandidateQuery], records: Iterable[Int], pages: Iterable[models.ListingKey]): Unit = {
    asked.foreach(query => reads.forget(Question.Candidate(query)))
    records.foreach(id => reads.forget(Question.FilmRecord(id)))
    pages.foreach(key => reads.forget(Question.VenuePage(key)))
  }

  override def fetch(questions: AnswerSource.Questions): AnswerSnapshot = pool.fold(super.fetch(questions))(fetchedOn(questions, _))

  /** A round of `questions` asked side by side on `threads`, each read from the feed's position the round began at,
   *  and counted to the batch's reads. */
  private def fetchedOn(questions: AnswerSource.Questions, threads: java.util.concurrent.ExecutorService): AnswerSnapshot = {
    val at   = reads.position()
    val read = IdentityLookups.fetched(questions, inner, [Q, A] => (kind: String, asked: Seq[Q], announce: Seq[Q] => Unit, ask: Q => A) =>
      round(kind, asked, threads)(announce)(ask))(askDetail(at), askQuery(at), askFilm(at))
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

  /** One round's questions of one kind: announced to `inner`, then asked side by side on `threads` -- a question whose
   *  ask failed there asked again here, one by one, as an ask the prefetch did not serve was. */
  private def round[Q, A](kind: String, asked: Seq[Q], threads: java.util.concurrent.ExecutorService)
                         (announce: Seq[Q] => Unit)(ask: Q => A): Map[Q, A] =
    if (asked.isEmpty) Map.empty else rounds.run {
      import scala.jdk.CollectionConverters._
      try {
        val tasks = asked.map(question => (() => ask(question)): java.util.concurrent.Callable[A])
        val got = fetching(phaseOf(kind) {
          batchesOf(announce(asked))
          threads.invokeAll(tasks.asJava).asScala.toSeq
        })
        fetchedAsks.addAndGet(asked.size.toLong)
        asksOf(kind).addAndGet(asked.size.toLong)
        asked.zip(got).map { case (question, future) => question -> scala.util.Try(future.get()).getOrElse(oneByOne(ask(question))) }.toMap
      } finally inner.prefetchAnswered()
    }
}

