package services.identity

import tools.costs.MeasuresPerformance
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, ObservationReads, Question}
import tools.SpecTimeouts
import ratchets.testsupport.ThePoint.thePoint

/** Which questions a change wakes (the owner, 2026-12-05: "never allow a relevant fact arriving to be missed - for it not
 *  to kick off reevaluation"): every question that read the key, unless the read it holds observed the change -- its
 *  fetch began at or after the change's position on the feed. Never by origin: who filed it, or in which round, excuses
 *  no one. A round's live asks file, then the round reads its gaps back (`StoredFirstLookups.fetch`): that read-back
 *  observed every filing before it, so the round's own filings wake none of its questions, and one after it wakes. */
class ObservationReadsSpec extends AnyFlatSpec with Matchers {

  private val (earlier, filer, later) = (CandidateQuery.Title("Before"), CandidateQuery.Title("Filer"), CandidateQuery.Title("After"))
  private def asked(reads: ObservationReads, query: CandidateQuery)(body: => Unit = ()) =
    { reads.reading(Question.Candidate(query))("k"); body }
  /** A live ask's filing of "k" on the thread asking `query`, as the batch adapter's live asks ran (`ModelLookups`). */
  private def filedBy(reads: ObservationReads, query: CandidateQuery, at: Long) = { reads.reading(Question.Candidate(query), at); reads.changed() }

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
    reads.reading(Question.Candidate(filer), reads.position())("k") // the read-back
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
    tools.SpecPool.shuttingDown(thread) {
      def lateFiling[C](file: => C) =
        thread.submit((() => { reads.reading(question, round); started.countDown(); answered.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true; file }): java.util.concurrent.Callable[C])
      val late = lateFiling(reads.changed())
      started.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      reads.reading(question, reads.position())("k") // the read-back, before the slow ask files
      answered.countDown()
      thePoint {
        reads.changedBy(Map("k" -> late.get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))).queries shouldBe Set(filer)
      }
    }
  }

  // Origin excuses no one: a question that filed a key and has not read it since read it before its own filing.
  "a question's own filing it never read back" should "wake it" in {
    val reads = new ObservationReads
    reads.reading(Question.Candidate(filer))("k")
    val change = reads.changed()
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
    thePoint {
      reads.changedBy(Map("k" -> none)).queries shouldBe Set(earlier, later)
      reads.changedBy(Seq("k")).queries shouldBe Set(earlier, later)
    }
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

  // Equality is the boundary: a read that began AT the change's position observed it; one position earlier did not.
  "a change at exactly the position a read began from" should "not wake it, and one position later wakes it" in {
    val reads = new ObservationReads
    val from  = reads.position()
    reads.reading(Question.Candidate(earlier), from)("k")
    reads.changedBy(Map("k" -> from)).queries shouldBe empty
    reads.changedBy(Map("k" -> (from + 1))).queries shouldBe Set(earlier)
  }

  // A different asker in flight at once: a question reading while another's reading is open files under its own name,
  // and the outer question, which read the key before the inner one filed, is woken by that filing.
  "a filing by a question asked while another's reading is open" should "wake the outer question that read the key before it" in {
    val reads = new ObservationReads
    val outer = reads.reading(Question.Candidate(earlier))
    outer("k")
    val inner = reads.reading(Question.Candidate(filer))
    inner("k")
    val change = reads.changed()
    reads.changedBy(Map("k" -> change)).queries shouldBe Set(earlier, filer)
    reads.reading(Question.Candidate(filer), reads.position())("k") // the inner one reads it back
    thePoint {
      reads.changedBy(Map("k" -> change)).queries shouldBe Set(earlier)
    }
  }

  "a key every question reads" should "be held as one string, whichever copy of it each read named" in {
    val reads = new ObservationReads
    // each store read builds its key afresh: three questions, three equal strings
    Seq(earlier, filer, later).foreach(query => reads.reading(Question.Candidate(query))(new String("tmdb_films:603")))
    reads.keyObjects shouldBe 1
    reads.changedBy(Seq("tmdb_films:603")).queries shouldBe Set(earlier, filer, later)
    reads.forget(Question.Candidate(earlier))
    reads.changedBy(Seq("tmdb_films:603")).queries shouldBe Set(filer, later)
    Seq(filer, later).foreach(query => reads.forget(Question.Candidate(query)))
    thePoint {
      reads.keys shouldBe 0
    }
  }

  private def readingOnce = {
    val reads   = new ObservationReads
    val reading = reads.reading(Question.Candidate(CandidateQuery.Title("lalka")))
    reading("tmdb_films:603")
    reads -> reading
  }

  "a question reading a key it already read" should "file nothing" in {
    val (reads, reading) = readingOnce
    reading("tmdb_films:603")
    reads.keys shouldBe 1
  }

  it should "allocate nothing" taggedAs MeasuresPerformance in {
    // every store read of a model passes through `read`: a re-read of a held key is most of them, and what it built
    // (an option, three closures, a copy of the question's keys) was noise enough to cross the index's heap budget
    // (SearchFilingsSpec, Main #3158 and #3162: 14.06 MB of 14.00)
    val (_, reading) = readingOnce
    val bytes = tools.costs.AllocationMeter.median(warmups = 3, runs = 5)((1 to 10000).foreach(_ => reading("tmdb_films:603")))
    bytes should be < 10000L
  }

  // The allocation budget above catches a re-read that files again only while the JIT has not scalar-replaced the filing's
  // closures: the mutant making `read` file every time was killed in one mutation run and survived the next (identity-2of12,
  // runs 52522408347 and 52522420642). Counting the filings into the readers' map catches it every time.
  it should "make no second filing into the readers' index" in {
    val filings = new java.util.concurrent.atomic.AtomicInteger()
    val readers = new java.util.concurrent.ConcurrentHashMap[String, ObservationReads.Readers]() {
      override def computeIfAbsent(key: String, make: java.util.function.Function[? >: String, ? <: ObservationReads.Readers]) = {
        filings.incrementAndGet(); super.computeIfAbsent(key, make)
      }
    }
    val reads = new ObservationReads(new java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked](), ObservationReads.Keeps.Every, readers)
    val reading = reads.reading(Question.Candidate(CandidateQuery.Title("lalka")))
    (1 to 3).foreach(_ => reading("tmdb_films:603"))
    filings.get shouldBe 1
  }

  "questions asked side by side" should "each be filed under every key it read, and each forgotten whole, with no monitor around them" in {
    // the threads a fetch's round asks on file at once: every one starts its asks together (a barrier, no sleep)
    val reads     = new ObservationReads
    val questions = (1 to 8).map(i => CandidateQuery.Title(s"Film $i"))
    val keys      = (1 to 50).map(i => s"tmdb_films:$i")
    val threads   = java.util.concurrent.Executors.newFixedThreadPool(questions.size)
    def together(each: CandidateQuery => Unit): Unit = {
      val start = new java.util.concurrent.CyclicBarrier(questions.size)
      val done  = questions.map(query => threads.submit((() => { start.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); each(query) }): java.util.concurrent.Callable[Unit]))
      done.foreach(_.get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
    }
    tools.SpecPool.shuttingDown(threads) {
      together { query => val asked = reads.reading(Question.Candidate(query)); keys.foreach(asked) }
      keys.foreach(key => reads.changedBy(Seq(key)).queries shouldBe questions.toSet)
      reads.keys shouldBe keys.size
      reads.keyObjects shouldBe keys.size
      together(query => reads.forget(Question.Candidate(query)))
      reads.keys shouldBe 0
      questions.foreach(query => reads.tracks(Question.Candidate(query)) shouldBe false)
    }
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
    val reading = reads.reading(question)
    reads.forget(question)
    reading("k")
    reads.tracks(question) shouldBe true
    reads.changedBy(Seq("k")).queries shouldBe Set(earlier)
    reads.forget(question)
    thePoint {
      reads.keys shouldBe 0
    }
  }

  // `filedInto` adds to the holder `computeIfAbsent` returned, then checks it is still the map's: a `forget` of the key's last
  // other reader on another thread drops the holder (`DropEmpty`) between the two, and the filing must go again into a fresh one.
  // The map here runs that forget right after the holder is handed back, the one interleaving, no sleeps. Not a bug: the retry
  // is the fix, and this holds it (ObservationReads.filedInto vs ObservationReads.forget, each on its own asking thread).
  "a key's last other reader forgotten while a question files into its holder" should "be filed again into a fresh holder, and still woken" in {
    val (other, filing) = (Question.Candidate(later), Question.Candidate(earlier))
    val onHolder = new java.util.concurrent.atomic.AtomicReference[Runnable](() => ())
    val reads    = new ObservationReads(new java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked](),
      ObservationReads.Keeps.Every, new ForgetsAfterHolder(onHolder))
    reads.reading(other)("k")
    onHolder.set(() => reads.forget(other))
    reads.reading(filing)("k")
    reads.tracks(other) shouldBe false
    thePoint {
      reads.changedBy(Seq("k")).queries shouldBe Set(earlier)
    }
  }

  /** A readers index running `race` once, right after the next holder is handed back: the other thread's forget. */
  private final class ForgetsAfterHolder(race: java.util.concurrent.atomic.AtomicReference[Runnable])
      extends java.util.concurrent.ConcurrentHashMap[String, ObservationReads.Readers] {
    override def computeIfAbsent(key: String, make: java.util.function.Function[? >: String, ? <: ObservationReads.Readers]) = {
      val held = super.computeIfAbsent(key, make)
      race.getAndSet(() => ()).run()
      held
    }
  }

  "an index of searches alone" should "keep a search's keys, and ignore a record's, a page's, and everything of the untracked one" in {
    val searches = ObservationReads.ofSearches()
    searches.readingSearch(filer)("k1")
    searches.readingRecord(models.TmdbId(1))("k2")
    searches.reading(Question.VenuePage(models.ListingKey.Native("v", "p", "t")))("k3")
    searches.trackedKeys shouldBe Set("k1")
    (searches.keepsPages, new ObservationReads().keepsPages, ObservationReads.Untracked.keepsPages) shouldBe (false, true, false)
    // The untracked index is one object for the whole JVM: asserting what it holds read every earlier test's writes into it,
    // and a mutation run's test-runner JVM keeps it across mutants -- one mutant making it keep a search filed keys that
    // later mutants' runs of this test failed on (the equivalent ObservationReads.scala:167 `false` "Killed" this way in
    // identity-2of12 run 52613703559, Survived under perTest in 52613754367). It hands out the reading that files nothing.
    ObservationReads.Untracked.readingSearch(filer) shouldBe theSameInstanceAs(ObservationReads.Ignored)
    ObservationReads.Untracked.readingRecord(models.TmdbId(1)) shouldBe theSameInstanceAs(ObservationReads.Ignored)
  }

  "an index of every question" should "name the keys its records and searches read, each a fetch of its own" in {
    val reads = new ObservationReads
    val start = reads.position()
    reads.readingSearch(earlier)("search")
    reads.readingRecord(models.TmdbId(7))("record")
    reads.trackedKeys shouldBe Set("search", "record")
    reads.position() should be >= start + 2
    reads.tracks(Question.FilmRecord(models.TmdbId(7))) shouldBe true
    reads.changedBy(Map("record" -> reads.changed())).films shouldBe Set(models.TmdbId(7))
  }

  /** A question index running `race` once, right after its first entry-making call returns: the other thread's forget. */
  private final class ForgetsAfterFirstEntry(race: java.util.concurrent.atomic.AtomicReference[Runnable])
      extends java.util.concurrent.ConcurrentHashMap[Question, ObservationReads.Asked] {
    private val spent = new java.util.concurrent.atomic.AtomicBoolean()
    private def raced[A](made: A): A = { if spent.compareAndSet(false, true) then race.get.run(); made }
    override def putIfAbsent(key: Question, value: ObservationReads.Asked) = raced(super.putIfAbsent(key, value))
    override def computeIfAbsent(key: Question, make: java.util.function.Function[? >: Question, ? <: ObservationReads.Asked]) =
      raced(super.computeIfAbsent(key, make))
  }
}
