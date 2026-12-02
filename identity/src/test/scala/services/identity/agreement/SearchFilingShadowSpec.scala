package services.identity.agreement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, Dependency, ObservationReads, Question, VoterFamily}

import scala.collection.mutable

/** The shadow of per-search filing ids ([[SearchFilingShadow]], docs/design/search-filing-ids.md stage 1): which
 *  searches a document's filing names, when each was filed against a receipt's check, and whether a receipt the shared
 *  id's re-read found moved was reached by them or missed. */
class SearchFilingShadowSpec extends AnyFlatSpec with Matchers {
  import SearchFilingShadowSpec._

  "a document's filing" should "name every search whose ask read it, a hit below the root and a shared suggestion list too, and no other" in {
    val world = new World
    world.ask(lalka, "q:lalka", "film:7")
    world.ask(imdb, "imdb:lalka", "find:tt1")
    world.ask(titled, "imdb:lalka", "imdbtitles:tt1")
    world.shadow.searchesReading("film:7") shouldBe Set(lalka)
    world.shadow.searchesReading("imdb:lalka") shouldBe Set(imdb, titled)
    world.shadow.searchesReading("find:tt1") shouldBe Set(imdb)
    world.shadow.searchesReading("film:8") shouldBe empty
    // asked again, it reads what its root holds now: the hit it no longer lists names it no more
    world.ask(lalka, "q:lalka", "film:9")
    world.shadow.searchesReading("film:7") shouldBe empty
    world.shadow.searchesReading("film:9") shouldBe Set(lalka)
  }

  "a filing" should "reach a receipt checked before it, and none checked at or after its version" in {
    val world = new World
    world.shadow.filed(Seq(lalka), version = 4)   // the stage's answers at 4 before it: 5 holds it
    world.shadow.reached(lalka, at = 4) shouldBe true
    world.shadow.reached(lalka, at = 5) shouldBe false
    world.shadow.reached(imdb, at = 0) shouldBe false
    world.shadow.filed(Seq(lalka), version = 2)   // an older version filed late keeps the latest
    world.shadow.reached(lalka, at = 4) shouldBe true
  }

  "a moved receipt" should "count as reached when its moved search was filed since its check" in {
    val world = new World
    world.shadow.filed(Seq(lalka), version = 1)
    world.moved(Map(search(lalka) -> 1L, search(imdb) -> 2L), search(lalka), at = 1)
    (world.reached, world.missed.toSeq) shouldBe ((1, Nil))
  }

  it should "count as missed when no filing of its own reached it, naming the receipt and the search" in {
    val world = new World
    world.shadow.filed(Seq(imdb), version = 1)   // another search filed: its read of imdb did not move
    world.moved(Map(search(lalka) -> 1L, search(imdb) -> 2L), search(lalka), at = 1)
    (world.reached, world.missed.toSeq) shouldBe ((0, Seq(("verdict", lalka, 1L))))
  }

  it should "count as reached when another of its reads that per-search filings reach moved, its moved search unfiled" in {
    val world = new World
    world.shadow.filed(Seq(imdb), version = 1)
    world.moved(Map(search(lalka) -> 1L, search(imdb) -> 2L), search(lalka), at = 1, movedToo = Set(search(imdb)))
    // a family's answer filed since that moved reaches it as well
    world.moved(Map(search(lalka) -> 1L, family -> 3L), search(lalka), at = 1, filed = Set(family.filing), movedToo = Set(family))
    (world.reached, world.missed.toSeq) shouldBe ((2, Nil))
  }

  it should "leave every read not a search to the shared index alone" in {
    val world = new World
    world.moved(Map(family -> 3L), family, at = 1)
    (world.reached, world.missed.toSeq) shouldBe ((0, Nil))
  }

  "the index" should "ask once at an apply's start each search a receipt came to name that it never saw asked, and file it" in {
    val world = new World
    world.ask(lalka, "q:lalka")
    Seq(lalka, imdb, imdb).foreach(world.shadow.held)
    world.shadow.primed(first = false)
    world.primed.toSeq shouldBe Seq(imdb)
    // what its documents' filings were before the index knew them is unknown: filed, a receipt checked before read again
    world.filed.toSeq shouldBe Seq(imdb)
    world.shadow.searchesReading("primed:i:lalka") shouldBe Set(imdb)
  }

  // prod, 2026-12-01/02: a restart's stored receipts read searches the worker before it filed after its last apply
  it should "file at the stage's first apply every search a stored receipt names, asked already or not" in {
    val world = new World
    world.ask(lalka, "q:lalka")
    Seq(lalka, imdb).foreach(world.shadow.held)
    world.shadow.primed(first = true)
    (world.primed.toSeq, world.filed.toSet) shouldBe ((Seq(imdb), Set(lalka, imdb)))
  }

  it should "drop at an apply's end a search released or no longer read, unless something still reads it" in {
    val world = new World
    world.ask(lalka, "q:lalka"); world.ask(imdb, "imdb:lalka")
    world.shadow.filed(Seq(lalka), version = 1)
    world.shadow.released(lalka); world.shadow.unread(Seq(imdb))
    world.shadow.pruned(_ == imdb)
    world.shadow.searchesReading("q:lalka") shouldBe empty
    world.shadow.reached(lalka, at = 0) shouldBe false
    world.shadow.searchesReading("imdb:lalka") shouldBe Set(imdb)
  }

  it should "hold the largest country's (document, search) pairs within its heap budget" in {
    val films    = IndexedSeq.tabulate(10000)(i => s"tmdb_films:${100000 + i}")
    val random   = new scala.util.Random(7)
    val searches = IndexedSeq.tabulate(7000) { i =>
      Question.Candidate(CandidateQuery.Title(s"title number $i")) -> (s"tmdb_queries:movie|en-GB|title number $i" +: Seq.fill(5)(films(random.nextInt(films.size))))
    }
    // each read names its document afresh, as the store builds its key on every read: the index keeps one string a
    // document. What building it allocates on this thread bounds what it holds from above, and reads alike whatever else
    // the test JVM does meanwhile (a used-heap reading after collections did not: 3.6 MB alone, 6.7 MB beside the other specs)
    var index: ObservationReads = null
    val bytes = tools.costs.AllocationMeter.medianFrom(warmups = 2, runs = 3)(new ObservationReads) { reads =>
      searches.foreach { case (question, documents) => reads.asking(question)(documents.foreach(document => reads.read(new String(document)))) }
      index = reads
    }
    index.keys should be > 15000
    info(tools.costs.PerformanceBudgets.AgreementSearchIndexHeap.render(bytes))
    tools.costs.PerformanceBudgets.AgreementSearchIndexHeap.check(bytes)
  }
}

object SearchFilingShadowSpec {
  val lalka: CandidateQuery  = CandidateQuery.Title("lalka")
  val imdb: CandidateQuery   = CandidateQuery.Imdb("lalka")
  val titled: CandidateQuery = CandidateQuery.ImdbTitled("lalka")
  def search(query: CandidateQuery): Dependency = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))
  val family: Dependency = Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Lalka"))

  /** A shadow over its own index, its counts, primes and filings of a search itself kept. */
  final class World {
    val reads  = new ObservationReads
    var reached = 0
    val missed = mutable.ArrayBuffer.empty[(String, CandidateQuery, Long)]
    val primed = mutable.ArrayBuffer.empty[CandidateQuery]
    val filed  = mutable.ArrayBuffer.empty[CandidateQuery]
    val shadow: SearchFilingShadow = new SearchFilingShadow(reads, query => { primed += query; ask(query, s"primed:${Dependency.queryId(query)}") },
      filed += _, new SearchFilingShadow.Sink {
        def reached(): Unit = World.this.reached += 1
        def missed(receipt: String, query: CandidateQuery, at: Long): Unit = World.this.missed += ((receipt, query, at))
      })
    /** `query` asked, reading `documents`. */
    def ask(query: CandidateQuery, documents: String*): Unit = reads.asking(Question.Candidate(query))(documents.foreach(reads.read))
    /** The receipt "verdict" (`receiptReads`, checked at `at`) found moved by `read`; of its other reads, `movedToo` moved and
     *  `filed` were filed since. */
    def moved(receiptReads: Map[Dependency, Long], read: Dependency, at: Long, filed: Set[String] = Set.empty, movedToo: Set[Dependency] = Set.empty): Unit =
      shadow.moved("verdict", read, at, receiptReads, Some(filed), (other, _) => !movedToo(other))
  }
}
