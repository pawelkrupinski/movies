package services.identity

import java.util.concurrent.atomic.AtomicReference
import services.identity.measures.{Film, Listing}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import _root_.tools.{DaemonExecutors, WhenFull}
import java.util.concurrent.{ConcurrentLinkedQueue, Executors}
import scala.jdk.CollectionConverters._
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads}

/** The model's lookups: a fetch asks a round's questions in parallel, each read still filed under its own question, and
 *  holds nothing for the asks after it -- a model batch's answers are its `BatchAnswers`' (BatchAnswersSpec). */
class TrackedLookupsSpec extends AnyFlatSpec with Matchers {

  /** A store: every question reads the key `q:<sortKey>`, on whatever thread asks, and answers
   *  what `answers` says now. */
  private class Store(reads: ObservationReads) extends IdentityLookups {
    val answers = new AtomicReference[Map[CandidateQuery, Seq[Hit]]](Map.empty)
    val askedOn = new ConcurrentLinkedQueue[(CandidateQuery, String)]()
    def hasDetail(listing: Listing): Boolean = false
    def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
    def candidates(query: CandidateQuery): Answer[Seq[Hit]] = {
      askedOn.add(query -> Thread.currentThread().getName)
      reads.read("q:" + query.sortKey)
      Answer.Known(answers.get.getOrElse(query, Nil))
    }
    def film(id: Int): Answer[Option[Film]] = Answer.Known(None)
  }

  private val queries = (1 to 20).map(i => CandidateQuery.Title(s"Film $i"))
  private def pool() = DaemonExecutors.boundedPool("prefetch", 4, Int.MaxValue, WhenFull.WaitForRoom)
  private def searched(lookups: IdentityLookups, asked: Seq[CandidateQuery]) = lookups.fetch(AnswerSource.Questions(searches = asked)).searches

  "a fetch" should "ask its questions on the pool, each once, and answer them all" in {
    val reads  = new ObservationReads
    val store  = new Store(reads)
    store.answers.set(queries.zipWithIndex.map { case (q, i) => q -> Seq(Hit(i, s"Film $i", None, None, 1)) }.toMap)
    val lookups = new TrackedLookups(store, reads, Some(pool()))
    searched(lookups, queries) shouldBe queries.map(q => q -> Answer.Known(store.answers.get()(q))).toMap
    store.askedOn.asScala.map(_._1).toSeq.sortBy(_.sortKey) shouldBe queries.sortBy(_.sortKey)   // each once
    store.askedOn.asScala.map(_._2).toSet shouldBe Set("prefetch")
  }

  it should "file every read under its own question, whatever thread made it" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads), reads, Some(pool()))
    searched(lookups, queries)
    queries.foreach(q => reads.changedBy(Seq("q:" + q.sortKey)).queries shouldBe Set(q))
  }

  it should "wake a question its round read in a batch before another question's ask filed what it read" in {
    // docs/design/resolver-answer-snapshot.md, stage 5: a question is read from the change feed's position its fetch
    // began at. Read from its own ask's, a filing between the round's batched store read and the ask (another region's
    // live ask, on another thread) was never read and woke no one: the question held the older content for good
    val reads = new ObservationReads
    val other = services.identity.vocabulary.Question.Candidate(CandidateQuery.Title("Another"))
    var filed = Option.empty[ObservationReads.Change]
    val store = new Store(reads) {
      override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[Int], details: Iterable[Listing]): Unit =
        if (queries.nonEmpty) filed = Some(reads.asking(other)(reads.changed()))   // the batched read, then the filing
    }
    val asked = queries.take(1)
    searched(new TrackedLookups(store, reads, Some(pool())), asked)
    reads.changedBy(Map("q:" + asked.head.sortKey -> filed.get)).queries shouldBe asked.toSet
  }

  "a released question" should "leave nothing behind in the reads index" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads), reads, Some(pool()))
    searched(lookups, queries)
    reads.keys shouldBe queries.size
    lookups.released(queries, Nil, Nil)
    reads.keys shouldBe 0
  }

  "a fetch" should "hold nothing for a later ask: an answer filed since is read" in {
    val reads   = new ObservationReads
    val store   = new Store(reads)
    val lookups = new TrackedLookups(store, reads, Some(pool()))
    val query   = queries.head
    searched(lookups, Seq(query))
    store.answers.set(Map(query -> Seq(Hit(9, "Film 1", None, Some(2026), 5))))   // the fill filed a new answer
    lookups.candidates(query) shouldBe Answer.Known(Seq(Hit(9, "Film 1", None, Some(2026), 5)))
  }

  // The store a fetch's round reads holds its documents until `prefetchAnswered` (`StoredTmdbLookups`); a second region's
  // round released them under the first's asks (the `held.clear` NPE of the 2026-09-30 parallel-regions experiment). The
  // second region's round waits its turn -- parked on its own round's result, no monitor -- and never enters the store
  // while the first is inside it.
  it should "hand the store one round at a time" in {
    val reads   = new ObservationReads
    val inside  = new java.util.concurrent.atomic.AtomicInteger()
    val most    = new java.util.concurrent.atomic.AtomicInteger()
    val entered = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    val calls   = new java.util.concurrent.atomic.AtomicInteger()
    val store   = new Store(reads) {
      override def prefetch(q: Iterable[CandidateQuery], f: Iterable[Int], d: Iterable[Listing]): Unit = {
        most.accumulateAndGet(inside.incrementAndGet(), math.max)
        if (calls.incrementAndGet() == 1) { entered.countDown(); release.await() }
      }
      override def prefetchAnswered(): Unit = { val _ = inside.decrementAndGet() }
    }
    val lookups = new TrackedLookups(store, reads, Some(pool()))
    val regions = Executors.newFixedThreadPool(2)
    try {
      val first = regions.submit(TrackedLookupsSpec.task(searched(lookups, queries.take(2))))
      entered.await()
      val asker  = new java.util.concurrent.atomic.AtomicReference[Thread]()
      val second = regions.submit(TrackedLookupsSpec.task { asker.set(Thread.currentThread); searched(lookups, queries.slice(2, 4)) })
      TrackedLookupsSpec.until(calls.get == 2 || second.isDone ||
        Option(asker.get).exists(thread => Set(Thread.State.BLOCKED, Thread.State.WAITING)(thread.getState)))
      // queued behind the first's store reads, never blocked on a monitor the first holds across them
      val queued = Option(asker.get).map(_.getState)
      release.countDown()
      first.get(); second.get()
      most.get shouldBe 1
      calls.get shouldBe 2
      queued should not contain Thread.State.BLOCKED
    } finally { release.countDown(); val _ = regions.shutdownNow() }
  }

  // A take-up's "reads: N prefetched in Xs" said nothing of WHICH reads: a UK restore spent 8-10 s
  // there with no way to tell detail pages from TMDB queries or film records. Each round asks
  // one kind, so each kind's count and time can be named.
  "the read report" should "name each kind's asks, and the store's own batched loads beside them" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads) { override def hasDetail(listing: Listing) = true }, reads, Some(pool()))
    val page    = Listing.of(models.Helios, models.CinemaMovie(models.Movie("Lalka"), models.Helios, None, Some("https://helios.pl/lalka"),
      None, Nil, Nil, Nil), services.movies.SingleCountryNormalizer.titleNormalizer)
    searched(lookups, queries)
    lookups.fetch(AnswerSource.Questions(records = Seq(1, 2, 3)))
    lookups.fetch(AnswerSource.Questions(pages = Seq(page)))
    val line = lookups.render
    line should startWith ("reads: 24 fetched in ")
    line should include ("queries 20 in ")
    line should include ("film records 3 in ")
    line should include ("detail pages 1 in ")
    line should include ("store batches ")
  }

  // TrackedLookups forwarded the trait by hand and dropped the release day and how the source numbers its films: the
  // trait's defaults stood in, a day read off the record and TMDB numbering, whatever the wrapped source said.
  "the tracked lookups" should "answer every question it does not track as the source it wraps does" in {
    val reads = new ObservationReads
    val day   = java.time.LocalDate.of(2026, 12, 8)
    val source = new Store(reads) {
      override def releaseDay(tmdbId: Int): Answer[Option[java.time.LocalDate]] = if (tmdbId == 7) Answer.Known(Some(day)) else Answer.Unknown
      override def numbersFilmsByTmdbId: Boolean = false
    }
    val lookups = new TrackedLookups(source, reads)
    lookups.releaseDay(7) shouldBe Answer.Known(Some(day))
    lookups.releaseDay(8) shouldBe Answer.Unknown
    lookups.numbersFilmsByTmdbId shouldBe false
  }
}

object TrackedLookupsSpec {
  /** `body` as a task an executor runs. */
  def task(body: => Unit): java.util.concurrent.Callable[Unit] = () => body

  /** Wait until `condition` holds -- a state another thread reaches, never a time -- failing past a bound no healthy run
   *  nears (a hang would otherwise hold the suite forever). */
  def until(condition: => Boolean): Unit = {
    var polls = 0
    while (!condition && polls < 200000) { java.util.concurrent.locks.LockSupport.parkNanos(50000L); polls += 1 }
    assert(condition, "the other thread never reached the state waited for")
  }
}
