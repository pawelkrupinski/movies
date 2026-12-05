package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, ObservationReads, Question}

/** Which questions a change wakes (the owner, 2026-12-05: "never allow a relevant fact arriving to be missed - for it not
 *  to kick off reevaluation"): every question that read the key, unless the read it holds observed the change -- its
 *  fetch began at or after the change's position on the feed. Never by origin: who filed it, or in which round, excuses
 *  no one. A round's live asks file, then the round reads its gaps back (`StoredFirstLookups.fetch`): that read-back
 *  observed every filing before it, so the round's own filings wake none of its questions, and one after it wakes. */
class ObservationReadsSpec extends AnyFlatSpec with Matchers {

  private val (earlier, filer, later) = (CandidateQuery.Title("Before"), CandidateQuery.Title("Filer"), CandidateQuery.Title("After"))
  private def asked(reads: ObservationReads, query: CandidateQuery)(body: => Unit = ()) =
    reads.asking(Question.Candidate(query)) { reads.read("k"); body }
  /** A live ask's filing of "k" on the thread asking `query`, as the batch adapter's live asks ran (`ModelLookups`). */
  private def filedBy(reads: ObservationReads, query: CandidateQuery, at: Long) = reads.asking(Question.Candidate(query), at)(reads.changed())

  "a change" should "wake every question whose read began before it, and none whose read began after" in {
    val reads = new ObservationReads
    asked(reads, earlier)()
    val change = filedBy(reads, filer, reads.position())
    asked(reads, filer)() // the round's read-back, after its own filing
    asked(reads, later)()
    reads.changedBy(Map("k" -> change)).queries shouldBe Set(earlier)
  }

  // (b) The round's live ask files, then its batched read-back reads the key at a later position: the read-back
  // observed the filing, so the round's question is not woken by it -- no self-loop, whoever filed it.
  "a round's own filing its read-back observed" should "not wake the round's question" in {
    val reads  = new ObservationReads
    val round  = reads.position()
    val change = filedBy(reads, filer, round)
    reads.asking(Question.Candidate(filer), reads.position())(reads.read("k")) // the read-back
    reads.changedBy(Map("k" -> change)).queries shouldBe empty
  }

  // (a) A slow live ask (a retry, a long response) files after the round's read-back read the key: that read did not
  // observe it, so the question is woken -- though the filing ran on the thread asking that very question.
  "a filing after the round's read-back" should "wake the question, though its own live ask filed it" in {
    val reads    = new ObservationReads
    val question = Question.Candidate(filer)
    val round    = reads.position()
    val started, answered = new java.util.concurrent.CountDownLatch(1)
    val thread = java.util.concurrent.Executors.newSingleThreadExecutor()
    try {
      def lateFiling[C](file: => C) =
        thread.submit((() => reads.asking(question, round) { started.countDown(); answered.await(); file }): java.util.concurrent.Callable[C])
      val late = lateFiling(reads.changed())
      started.await()
      reads.asking(question, reads.position())(reads.read("k")) // the read-back, before the slow ask files
      answered.countDown()
      reads.changedBy(Map("k" -> late.get())).queries shouldBe Set(filer)
    } finally thread.shutdownNow()
  }

  // Origin excuses no one: a question that filed a key and has not read it since read it before its own filing.
  "a question's own filing it never read back" should "wake it" in {
    val reads = new ObservationReads
    val change = reads.asking(Question.Candidate(filer)) { reads.read("k"); reads.changed() }
    reads.changedBy(Map("k" -> change)).queries shouldBe Set(filer)
  }

  // (e) A change filed by another round's question, or by none (a venue page read, a sweep's re-fetch): every question
  // whose read began before it is woken.
  "a change from another round" should "wake every question that read the key before it" in {
    val reads = new ObservationReads
    asked(reads, earlier)()
    asked(reads, later)()
    val other = filedBy(reads, filer, reads.position())
    reads.changedBy(Map("k" -> other)).queries shouldBe Set(earlier, later)
    val none  = reads.changed()
    reads.changedBy(Map("k" -> none)).queries shouldBe Set(earlier, later)
    reads.changedBy(Seq("k")).queries shouldBe Set(earlier, later)
  }

  // (c) The model holds a question's answer in more than one place: the corpus keeps the record it read through an
  // outage (Failed, given up on) while a family's round reads it again after filing it. The question's one position is
  // the round's read-back, which observed the filing; the corpus's copy did not, so a question the model holds open is
  // woken whatever its position (Main #3325: the outage pass's 2013 "Catching Fire" left Odeon's listing on Sunrise on
  // the Reaping after TMDB came back).
  "a change a question's read-back observed" should "still wake it while the model holds it open" in {
    val reads = new ObservationReads
    val change = filedBy(reads, filer, reads.position())
    asked(reads, filer)() // read back after the filing
    asked(reads, later)()
    reads.changedBy(Map("k" -> change), holdsOpen = Set(Question.Candidate(filer), Question.Candidate(later))).queries shouldBe Set(filer, later)
    reads.changedBy(Map("k" -> change)).queries shouldBe empty
  }

  "a key every question reads" should "be held as one string, whichever copy of it each read named" in {
    val reads = new ObservationReads
    // each store read builds its key afresh: three questions, three equal strings
    Seq(earlier, filer, later).foreach(query => reads.asking(Question.Candidate(query))(reads.read(new String("tmdb_films:603"))))
    reads.keyObjects shouldBe 1
    reads.changedBy(Seq("tmdb_films:603")).queries shouldBe Set(earlier, filer, later)
    reads.forget(Question.Candidate(earlier))
    reads.changedBy(Seq("tmdb_films:603")).queries shouldBe Set(filer, later)
    Seq(filer, later).foreach(query => reads.forget(Question.Candidate(query)))
    reads.keys shouldBe 0
  }

  "a question reading a key it already read" should "file nothing, allocating nothing" in {
    // every store read of a model passes through `read`: a re-read of a held key is most of them, and what it built
    // (an option, three closures, a copy of the question's keys) was noise enough to cross the index's heap budget
    // (SearchFilingsSpec, Main #3158 and #3162: 14.06 MB of 14.00)
    val reads = new ObservationReads
    val bytes = reads.asking(Question.Candidate(CandidateQuery.Title("lalka"))) {
      reads.read("tmdb_films:603")
      tools.costs.AllocationMeter.median(warmups = 3, runs = 5)((1 to 10000).foreach(_ => reads.read("tmdb_films:603")))
    }
    bytes should be < 10000L
    reads.keys shouldBe 1
  }

  "questions asked side by side" should "each be filed under every key it read, and each forgotten whole, with no monitor around them" in {
    // the threads a fetch's round asks on file at once: every one starts its asks together (a barrier, no sleep)
    val reads     = new ObservationReads
    val questions = (1 to 8).map(i => CandidateQuery.Title(s"Film $i"))
    val keys      = (1 to 50).map(i => s"tmdb_films:$i")
    val threads   = java.util.concurrent.Executors.newFixedThreadPool(questions.size)
    def together(each: CandidateQuery => Unit): Unit = {
      val start = new java.util.concurrent.CyclicBarrier(questions.size)
      val done  = questions.map(query => threads.submit((() => { start.await(); each(query) }): java.util.concurrent.Callable[Unit]))
      done.foreach(_.get())
    }
    try {
      together(query => reads.asking(Question.Candidate(query))(keys.foreach(reads.read)))
      keys.foreach(key => reads.changedBy(Seq(key)).queries shouldBe questions.toSet)
      reads.keys shouldBe keys.size
      reads.keyObjects shouldBe keys.size
      together(query => reads.forget(Question.Candidate(query)))
      reads.keys shouldBe 0
      questions.foreach(query => reads.tracks(Question.Candidate(query)) shouldBe false)
    } finally threads.shutdownNow()
  }

  // `filed` made a question's entry with putIfAbsent and read it back with get: a `forget` (the question asked anew on
  // another thread) between the two left get null, and `asked.add` threw a NullPointerException (IdentityDriftSlicesSpec,
  // 2026-12-03). The map here runs that forget right after the first entry-making call, the one interleaving, no sleeps.
  "a question forgotten while its first read is being filed" should "be filed again into a fresh entry, never throw" in {
    val question = Question.Candidate(earlier)
    val onFirstEntry = new java.util.concurrent.atomic.AtomicReference[Runnable](() => ())
    val index = new ForgetsAfterFirstEntry(onFirstEntry)
    val reads = new ObservationReads(index)
    onFirstEntry.set(() => reads.forget(question))
    reads.asking(question) { reads.forget(question); reads.read("k") }
    reads.tracks(question) shouldBe true
    reads.changedBy(Seq("k")).queries shouldBe Set(earlier)
    reads.forget(question)
    reads.keys shouldBe 0
  }

  /** A question index running `race` once, right after its first entry-making call returns: the other thread's forget. */
  private final class ForgetsAfterFirstEntry(race: java.util.concurrent.atomic.AtomicReference[Runnable])
      extends java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked] {
    private val spent = new java.util.concurrent.atomic.AtomicBoolean()
    private def raced[A](made: A): A = { if (spent.compareAndSet(false, true)) race.get.run(); made }
    override def putIfAbsent(key: Question, value: ObservationReads.Asked) = raced(super.putIfAbsent(key, value))
    override def computeIfAbsent(key: Question, make: java.util.function.Function[? >: Question, ? <: ObservationReads.Asked]) =
      raced(super.computeIfAbsent(key, make))
  }
}
