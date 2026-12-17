package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, Question}

import java.util.concurrent.{ConcurrentLinkedQueue, Executors}
import java.util.concurrent.atomic.AtomicInteger
import tools.ThePoint.thePoint

/** One model batch's answers: every question asked once, on whatever thread and through whichever read (one by one or
 *  a round's fetch), and every reader reads that one answer; a released or failed question is asked anew. */
class BatchAnswersSpec extends AnyFlatSpec with Matchers {

  /** A store answering each search with a hit numbered by how many times it was asked: two asks, two versions. */
  private class Filing(reads: ObservationReads = ObservationReads.Untracked) extends PagelessLookups {
    val asks = new ConcurrentLinkedQueue[CandidateQuery]()
    def candidates(query: CandidateQuery): Answer[Seq[Hit]] = answered(query, reads.reading(Question.Candidate(query)))
    /** `query` asked, its key read through `reading`. */
    protected def answered(query: CandidateQuery, reading: ObservationReads.Reading): Answer[Seq[Hit]] = {
      asks.add(query)
      reading("q:" + query.sortKey)
      val n = asks.toArray.count(_ == query)
      Answer.Known(Seq(Hit(TmdbId(n), s"version $n", None, None, 1)))
    }
    def film(id: TmdbId): Answer[Option[Film]] = Answer.Known(None)
  }

  private val queries = (1 to 6).map(i => CandidateQuery.Title(s"Film $i"))

  "a batch" should "ask each question once, one by one or in a round, and read every reader the one answer" in {
    val store = new Filing
    val batch = new BatchAnswers(store)
    val first = batch.candidates(queries.head)
    thePoint {
      batch.fetch(AnswerSource.Questions(searches = queries)).searches(queries.head) shouldBe first
      batch.candidates(queries.head) shouldBe first
      queries.map(batch.candidates) shouldBe batch.fetch(AnswerSource.Questions(searches = queries)).searches.toSeq.sortBy(_._1.sortKey).map(_._2)
      store.asks.size shouldBe queries.size
    }
  }

  it should "ask a released question anew" in {
    val store = new Filing
    val batch = new BatchAnswers(store)
    batch.candidates(queries.head)
    batch.released(Seq(queries.head), Nil, Nil)
    thePoint {
      batch.candidates(queries.head) shouldBe Answer.Known(Seq(Hit(TmdbId(2), "version 2", None, None, 1)))
    }
  }

  it should "hold nothing of a failed ask: its next reader asks again" in {
    val calls = new AtomicInteger()
    val store = new Filing {
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
        if (calls.incrementAndGet() == 1) throw new IllegalStateException("store down") else super.candidates(query)
    }
    val batch = new BatchAnswers(store)
    thePoint {
      an[IllegalStateException] should be thrownBy batch.candidates(queries.head)
      batch.candidates(queries.head) shouldBe Answer.Known(Seq(Hit(TmdbId(1), "version 1", None, None, 1)))
    }
  }

  "a new batch" should "read what was filed since the last" in {
    val store = new Filing
    new BatchAnswers(store).candidates(queries.head)
    thePoint {
      new BatchAnswers(store).candidates(queries.head) shouldBe Answer.Known(Seq(Hit(TmdbId(2), "version 2", None, None, 1)))
    }
  }

  // A take-up resolves its regions side by side (IncrementalResolver's `takeUpThreads`), and two regions may ask one
  // question at once. Each ask was its own: the second's `reads.asking` forgot the keys the first had read so far, so a
  // change to one woke neither, and the store was asked twice (bd250e9980). In one batch the second waits for the first.
  "two regions asking one question at once" should "make one ask, and get its one answer, every read filed under it" in {
    val reads   = new ObservationReads
    val entered = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    val query   = queries.head
    val store   = new Filing(reads) {
      private val calls = new AtomicInteger()
      override def candidates(q: CandidateQuery): Answer[Seq[Hit]] = {
        val reading = reads.reading(Question.Candidate(q))
        reading("early:" + q.sortKey)                     // read before the other region's ask began
        if (calls.incrementAndGet() == 1) { entered.countDown(); release.await() }
        answered(q, reading)
      }
    }
    val lookups = new BatchAnswers(new TrackedLookups(store, reads))
    val regions = Executors.newFixedThreadPool(2)
    val answers = try {
      val first = regions.submit(() => lookups.candidates(query))
      entered.await()
      val asker  = new java.util.concurrent.atomic.AtomicReference[Thread]()
      val second = regions.submit(() => { asker.set(Thread.currentThread); lookups.candidates(query) })
      // the second region is either asking the store too, or waiting on the first's ask
      TrackedLookupsSpec.until(store.asks.size == 2 ||
        Option(asker.get).exists(_.getState == Thread.State.WAITING) || second.isDone)
      release.countDown()
      Seq(first.get, second.get)
    } finally { release.countDown(); val _ = regions.shutdownNow() }
    thePoint {
      answers shouldBe Seq.fill(2)(Answer.Known(Seq(Hit(TmdbId(1), "version 1", None, None, 1))))
      store.asks.size shouldBe 1
      reads.changedBy(Seq("early:" + query.sortKey)).queries shouldBe Set(query)
      reads.changedBy(Seq("q:" + query.sortKey)).queries shouldBe Set(query)
    }
  }
}
