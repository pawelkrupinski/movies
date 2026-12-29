package services.identity

import models.TmdbId
import java.util.concurrent.ConcurrentHashMap

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, Question, TitleDecorations}
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** What a model batch reads, counted ([[BatchReads]], stage 0 of docs/design/resolver-answer-snapshot.md): the asks, the
 *  repeats inside one resolve, and the answers read in more than one version. A filing that lands between the corpus
 *  context's read of a question and the region's is the version the counter exists to find (Main #2712, #2716, #2717). */
class BatchReadsSpec extends AnyFlatSpec with Matchers {

  private val normalizer  = SingleCountryNormalizer.titleNormalizer
  private val calibration = IdentityCalibration.fromResource("services/identity/test-calibration.json").get
  private val corpus      = GeneratedIdentityCorpus.generate(7L, normalizer, films = 8, listings = 30)

  /** `inner`, except that every search is `Unknown` the first time it is asked and answered from then on: the fill's
   *  filing, landing right after the first reader (the corpus context's) has read the question. */
  private final class FilingAfterFirstRead(inner: IdentityLookups) extends ForwardingIdentityLookups(inner) {
    val asked = new ConcurrentHashMap[CandidateQuery, Integer]()
    val filed = ConcurrentHashMap.newKeySet[CandidateQuery]()
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
      if asked.merge(query, 1, (a, b) => a + b) == 1 then Answer.Unknown
      else { val answer = inner.candidates(query); if answer != Answer.Unknown then filed.add(query); answer }
    /** The questions read first unanswered and later answered: each a second version. */
    def answeredLater: Int = filed.size
  }

  /** A model over `lookups` tracked and counted: the model, and the lookups holding its last batch's counts. */
  private def modelOver(lookups: IdentityLookups, reads: BatchReads) = {
    val tracked = new TrackedLookups(lookups, new ObservationReads, reads)
    tracked -> new IncrementalResolver(tracked, normalizer, calibration, decorations = TitleDecorations.None, store = new InMemoryIdentityModelStore)
  }

  "a batch whose lookups answer one version" should "count its asks, and no answer read in two versions" in {
    val reads = new BatchReads
    val (tracked, model) = modelOver(corpus.lookups, reads)
    model.batch(seen = corpus.listings)
    val counts = tracked.lastBatchReads
    counts.asks should be > 0L
    counts.versions shouldBe 0L
    counts.untracked shouldBe 0L
  }

  // Stage 0 counted these at the base: the corpus context and a region each asked the question, and a filing landing
  // between them made two versions. Since stage 2 a batch asks each question once (`BatchAnswers`), so there are none.
  "a filing landing between the context's read and the region's" should "be read in one version: the batch asks once" in {
    val reads    = new BatchReads
    val lookups  = new FilingAfterFirstRead(corpus.lookups)
    val (tracked, model) = modelOver(lookups, reads)
    model.batch(seen = corpus.listings)
    val counts = tracked.lastBatchReads
    counts.asks should be > 0L
    counts.versions shouldBe 0L
    lookups.answeredLater shouldBe 0
  }

  "the counts" should "belong to the last batch only, and stay unchanged by what the lookups answer" in {
    val reads   = new BatchReads
    val (tracked, counted) = modelOver(corpus.lookups, reads)
    val plain   = new IncrementalResolver(corpus.lookups, normalizer, calibration, decorations = TitleDecorations.None, store = new InMemoryIdentityModelStore)
    counted.batch(seen = corpus.listings); plain.batch(seen = corpus.listings)
    ResolutionSignature.of(counted) shouldBe ResolutionSignature.of(plain)
    val first = tracked.lastBatchReads
    counted.batch(gone = corpus.listings.take(1).map(_.key))
    thePoint {
      tracked.lastBatchReads.asks should be < first.asks
    }
  }

  "a batch with no room left to remember" should "count what it could not compare, and keep its map within the bound" in {
    val reads = new BatchReads(trackedQuestions = 3)
    val (tracked, model) = modelOver(new FilingAfterFirstRead(corpus.lookups), reads)
    model.batch(seen = corpus.listings)
    tracked.lastBatchReads.untracked should be > 0L
  }

  "reads outside any batch" should "count nothing" in {
    val reads   = new BatchReads
    val tracked = new TrackedLookups(corpus.lookups, new ObservationReads, reads)
    tracked.film(TmdbId(1))
    reads.lastFinished shouldBe BatchReads.Counts.None
  }

  // The batch is the lookups it hands down, not the thread that opened it: a read through them counts whichever thread
  // makes it, and a read beside them through the tracked lookups themselves (a projection's, the agreement stage's)
  // counts nothing, on the batch's own thread too.
  "a read through the batch's lookups" should "count to the batch on any thread, and one beside them nothing" in {
    val reads   = new BatchReads
    val tracked = new TrackedLookups(corpus.lookups, new ObservationReads, reads)
    tracked.inBatch { (batch: IdentityLookups) =>
      val pool = java.util.concurrent.Executors.newSingleThreadExecutor()
      try pool.submit(() => batch.film(TmdbId(1))).get() finally pool.shutdown()
      tracked.film(TmdbId(2))
    }
    tracked.lastBatchReads.asks shouldBe 1L
  }

  // Each way two reads of one question can differ, counted once by what the two reads were.
  private def search(text: String) = Question.Candidate(CandidateQuery.Title(text))
  private def counted(reads: BatchReads)(body: BatchReads.Reading => Unit): BatchReads.Counts = { reads.inBatch(body); reads.lastFinished }

  "answers of one question that differ between reads" should "count as the versions the two reads were, and the repeats of a resolve" in {
    val counts = counted(new BatchReads) { reading =>
      def read(q: Question, answer: String, served: BatchReads.Served, in: BatchReads.Reading = reading) = in.read(q, Answer.Known(answer), served)
      read(search("outside"), "a", BatchReads.Served.Singly); read(search("outside"), "b", BatchReads.Served.Singly)
      read(search("served"), "a", BatchReads.Served.Singly);  read(search("served"), "b", BatchReads.Served.Prefetched)
      read(search("region"), "a", BatchReads.Served.Singly);  read(search("region"), "b", BatchReads.Served.Singly, reading.inResolve)
      val first = reading.inResolve
      read(search("resolve"), "a", BatchReads.Served.Singly, first); read(search("resolve"), "b", BatchReads.Served.Singly, reading.inResolve)
      read(search("same"), "a", BatchReads.Served.Singly, first); read(search("same"), "a", BatchReads.Served.Singly, first)
    }
    counts shouldBe BatchReads.Counts(asks = 10, repeats = 1, contextRegion = 1, prefetchSingle = 1, inResolve = 1, outside = 1, untracked = 0)
    counts.versions shouldBe 4L
  }

  "a batch of no room" should "hand its body the uncounted reading, and one of little room count the asks it cannot remember" in {
    val off = new BatchReads(trackedQuestions = 0)
    off.inBatch { reading => reading.read(search("a"), Answer.Known("a"), BatchReads.Served.Singly); reading.inResolve shouldBe theSameInstanceAs (BatchReads.Reading.Uncounted) }
    off.lastFinished shouldBe BatchReads.Counts.None
    val small = counted(new BatchReads(trackedQuestions = 1)) { reading =>
      Seq("a", "b", "b").foreach(text => reading.read(search(text), Answer.Known(text), BatchReads.Served.Singly))
      reading.read(search("a"), Answer.Known("changed"), BatchReads.Served.Singly)
    }
    small shouldBe BatchReads.Counts(asks = 4, repeats = 0, contextRegion = 0, prefetchSingle = 0, inResolve = 0, outside = 1, untracked = 2)
  }

  "a round's served answers" should "count each search and record as one prefetched ask" in {
    val snapshot = AnswerSnapshot(Map(CandidateQuery.Title("a") -> Answer.Known(Nil), CandidateQuery.Title("b") -> Answer.Unknown),
      Map(TmdbId(7) -> Answer.Failed), Map.empty, Map.empty)
    val counts = counted(new BatchReads)(_.served(AnswerSource.Questions(searches = Seq(CandidateQuery.Title("a"), CandidateQuery.Title("b")),
      records = Seq(TmdbId(7))), snapshot))
    counts shouldBe BatchReads.Counts(asks = 3, repeats = 0, contextRegion = 0, prefetchSingle = 0, inResolve = 0, outside = 0, untracked = 0)
  }

  "threads reading changing answers of one question at once" should "count every ask, and never a version more than the answers changed" in {
    val threads = 8; val each = 2000
    val reads   = new BatchReads
    val pool    = java.util.concurrent.Executors.newFixedThreadPool(threads)
    try reads.inBatch { reading =>
      val done = (0 until threads).map(t => pool.submit(() => { (0 until each).foreach(i => reading.read(search("q"), Answer.Known(s"${i % 3}-$t"), BatchReads.Served.Singly)); 0 }))
      done.foreach(_.get())
    } finally pool.shutdown()
    val counts = reads.lastFinished
    counts.asks shouldBe (threads * each).toLong
    counts.versions should (be > 0L and be < counts.asks)
  }
}
