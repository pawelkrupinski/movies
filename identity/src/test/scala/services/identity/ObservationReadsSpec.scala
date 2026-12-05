package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, ObservationReads, Question}

/** Which questions a change wakes: those that read the key before it changed. The question whose own ask filed it has
 *  read what it filed (`StoredFirstLookups`), and one asked after the change read the new value -- neither is asked
 *  again. A change no question filed (a venue page read, a sweep's re-fetch) wakes every reader, as it always did. */
class ObservationReadsSpec extends AnyFlatSpec with Matchers {

  private val (earlier, filer, later) = (CandidateQuery.Title("Before"), CandidateQuery.Title("Filer"), CandidateQuery.Title("After"))
  private def asked(reads: ObservationReads, query: CandidateQuery)(body: => Unit = ()) =
    reads.asking(Question.Candidate(query)) { reads.read("k"); body }

  "a change a question filed" should "wake every earlier reader but its filer, and no later one" in {
    val reads = new ObservationReads
    asked(reads, earlier)()
    var change = Option.empty[ObservationReads.Change]
    asked(reads, filer) { change = Some(reads.changed()) }
    asked(reads, later)()
    reads.changedBy(Map("k" -> change.get)).queries shouldBe Set(earlier)
  }

  // Two filings of one key in one drain window merge into one change (IdentityModelService's queue). Only the newest
  // filer has read what the key now holds: the earlier one read content the later filing replaced, so it is asked
  // again. Excusing both left Odeon's "Catching Fire (2026)" holding a search read from before the fill's record of
  // 101299 replaced it, on Sunrise on the Reaping (Main #2716, HardClusterConvergence's outage pass, 1 run in 8).
  it should "wake, of two filers of one key merged, the one whose filing the other replaced" in {
    val reads = new ObservationReads
    var first, second = Option.empty[ObservationReads.Change]
    asked(reads, earlier) { first = Some(reads.changed()) }
    asked(reads, filer) { second = Some(reads.changed()) }
    reads.changedBy(Map("k" -> first.get.merge(second.get))).queries shouldBe Set(earlier)
    reads.changedBy(Map("k" -> second.get.merge(first.get))).queries shouldBe Set(earlier)
  }

  // The batch adapter (StoredFirstLookups.fetch) reads a gap back from the store after its live ask filed it, as a fetch
  // of its own: the question's position moves past its own filing. The model's corpus still holds the record it read
  // before -- Failed, its 503 given up on -- so the question it holds open is woken whatever its position: the outage
  // pass's 2013 "Catching Fire" left Odeon's listing on Sunrise on the Reaping after TMDB came back (Main #3325).
  "a change a question filed" should "wake it while the model holds it open, though it was read again after its filing" in {
    val reads = new ObservationReads
    var change = Option.empty[ObservationReads.Change]
    asked(reads, filer) { change = Some(reads.changed()) }
    asked(reads, filer)() // read back after its own filing
    asked(reads, later)()
    reads.changedBy(Map("k" -> change.get), holdsOpen = Set(Question.Candidate(filer), Question.Candidate(later))).queries shouldBe Set(filer, later)
    reads.changedBy(Map("k" -> change.get)).queries shouldBe empty
  }

  "a change no question filed" should "wake every question that reads the key" in {
    val reads = new ObservationReads
    asked(reads, earlier)()
    val change = reads.changed()
    asked(reads, later)()
    reads.changedBy(Map("k" -> change)).queries shouldBe Set(earlier, later)
    reads.changedBy(Seq("k")).queries shouldBe Set(earlier, later)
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
