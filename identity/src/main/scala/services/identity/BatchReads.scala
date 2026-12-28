package services.identity

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import services.identity.vocabulary.{Answer, Question}

/**
 * What the model's tracked lookups ([[TrackedLookups]]) answered in one model batch ([[IncrementalResolver.batch]] or
 * its take-up): the measurement that tells whether a decision ever reads one question in two versions
 * (docs/design/resolver-answer-snapshot.md, stage 0). Only a measurement: it changes no answer and no decision.
 *
 *  - `asks`: every search, record and venue page read through the batch's [[BatchReads.Reading]];
 *  - `repeats`: asks of a question the same resolve had asked before;
 *  - the versions: an ask whose answer differs from the batch's earlier read of the same question, by what the two
 *    reads were: the corpus context's against a region's (`contextRegion`), one served from a prefetch against one asked
 *    one by one (`prefetchSingle`), two inside one or more resolves (`inResolve`: a live ask or a filing mid-decision),
 *    or two outside any (`outside`);
 *  - `untracked`: asks of a question the batch had no room left to remember (more than [[BatchReads.TrackedQuestions]]
 *    distinct ones), counted but not compared.
 *
 * COST. Per ask: one `Question` (a few words, garbage at once unless kept), one hash of the answer, one concurrent-map
 * operation, and for a resolve's repeats one set add. HEAP: the per-batch map holds at most [[BatchReads.TrackedQuestions]]
 * entries of about 90 bytes (question, node, boxed long): 5 MB at its most, dropped when the batch ends; a resolve's
 * set holds that resolve's distinct questions and goes with it. Nothing else is kept: the totals are seven longs.
 */
final class BatchReads(trackedQuestions: Int = BatchReads.TrackedQuestions) {
  import BatchReads.*

  private val closed = new java.util.concurrent.atomic.AtomicReference[Counts](Counts.None)

  /** The counts of the last batch that finished. */
  def lastFinished: Counts = closed.get()

  /** `body` as one batch, handed the batch's [[Reading]]: only what is read through it, and through the resolves it
   *  opens ([[Reading.inResolve]]), is counted -- so another reader of the same lookups (a projection, the agreement
   *  stage) never reads as one of the batch's. Its counts are [[lastFinished]] once it ends. */
  def inBatch[A](body: Reading => A): A = if trackedQuestions <= 0 then body(Reading.Uncounted) else {
    val batch = new Open(trackedQuestions)
    try body(new Reading(Some(batch), None)) finally closed.set(batch.counts)
  }
}

object BatchReads {
  /** Distinct questions a batch remembers an answer of, to find a second version: 5 MB at 90 bytes each. */
  val TrackedQuestions = 50000

  /** A batch counted nothing: for every caller that measures no batch. */
  val Off: BatchReads = new BatchReads(0)

  final case class Counts(asks: Long, repeats: Long, contextRegion: Long, prefetchSingle: Long, inResolve: Long,
                          outside: Long, untracked: Long) {
    /** Answers read in more than one version, whatever the two reads were. */
    def versions: Long = contextRegion + prefetchSingle + inResolve + outside
  }
  object Counts { val None: Counts = Counts(0, 0, 0, 0, 0, 0, 0) }

  /** How a read was answered: from a prefetch, or asked one by one. */
  enum Served derives CanEqual { case Prefetched, Singly }

  /** Where a read is counted: the batch it is one of, and the resolve inside it whose repeats are its own -- handed down
   *  with the lookups that read ([[TrackedLookups]]), whatever thread reads through them. */
  final class Reading private[BatchReads] (batch: Option[Open], resolve: Option[java.util.Set[Question]]) {
    /** An ask of `question`, answered `answer`: `served` from a prefetch, else asked one by one. */
    def read(question: => Question, answer: Answer[?], served: Served): Unit = batch.foreach(_.read(question, answer, served, resolve))
    /** What a round of `questions` served (`snapshot`): each search, record and venue page it answered, as `served`. */
    def served(questions: AnswerSource.Questions, snapshot: AnswerSnapshot): Unit = {
      snapshot.searches.foreach { case (query, answer) => read(Question.Candidate(query), answer, Served.Prefetched) }
      snapshot.records.foreach { case (id, answer) => read(Question.FilmRecord(id), answer, Served.Prefetched) }
      questions.pages.foreach(listing => snapshot.page(listing).flatten.foreach(answer => read(Question.VenuePage(listing.key), answer, Served.Prefetched)))
    }
    /** One resolve of this batch: its repeats are its own. */
    def inResolve: Reading = if batch.isEmpty then this else new Reading(batch, Some(ConcurrentHashMap.newKeySet[Question]()))
  }
  object Reading {
    /** No batch's: counts nothing. */
    val Uncounted: Reading = new Reading(None, None)
  }

  // What a question's latest read was: its answer's hash in the low 32 bits, then whether it was inside a resolve and
  // whether a prefetch served it.
  private def packed(hash: Int, inResolve: Boolean, served: Served): java.lang.Long =
    (hash.toLong & 0xFFFFFFFFL) | (if inResolve then 1L << 32 else 0L) | (if served == Served.Prefetched then 1L << 33 else 0L)

  private def hashOf(read: java.lang.Long): Long    = read.longValue & 0xFFFFFFFFL
  private def inResolveRead(read: java.lang.Long)   = (read.longValue & (1L << 32)) != 0
  private def servedRead(read: java.lang.Long)      = (read.longValue & (1L << 33)) != 0

  private[BatchReads] final class Open(room: Int) {
    private val asks, repeats, contextRegion, prefetchSingle, inResolve, outside, untracked = new AtomicLong()
    private val latest = new ConcurrentHashMap[Question, java.lang.Long]()
    private val held   = new AtomicInteger()

    def read(question: => Question, answer: Answer[?], served: Served, resolve: Option[java.util.Set[Question]]): Unit = {
      val asked = question
      asks.incrementAndGet()
      resolve.foreach(set => if !set.add(asked) then { repeats.incrementAndGet(): Unit })
      val now   = packed(answer.hashCode, resolve.isDefined, served)
      val first = if held.get < room then latest.putIfAbsent(asked, now) else latest.get(asked)
      Option(first).fold(remembered())(moved(asked, _, now))
    }

    /** The answer to `asked` moved from `seen` to `now`: counted by the one read that swaps it in, so two threads reading
     *  the same change at once count it once (a put after a compare counted it twice). */
    @scala.annotation.tailrec
    private def moved(asked: Question, seen: java.lang.Long, now: java.lang.Long): Unit =
      if hashOf(seen) != hashOf(now) then {
        // a question once held is never removed (`latest` only takes puts and replaces): a lost swap re-reads its value
        if latest.replace(asked, seen, now) then { versionOf(seen, now).incrementAndGet(); () }
        else moved(asked, latest.get(asked), now)
      }

    /** A question read for the first time: kept while there is room, else counted as not compared. */
    private def remembered(): Unit = if held.get < room then { held.incrementAndGet(); () } else { untracked.incrementAndGet(); () }

    /** The counter for an answer that differs from the one read `before`: by what the two reads were. */
    private def versionOf(before: java.lang.Long, now: java.lang.Long): AtomicLong =
      if inResolveRead(before) != inResolveRead(now) then contextRegion
      else if servedRead(before) != servedRead(now) then prefetchSingle
      else if inResolveRead(now) then inResolve
      else outside

    def counts: Counts = Counts(asks.get, repeats.get, contextRegion.get, prefetchSingle.get, inResolve.get, outside.get, untracked.get)
  }
}
