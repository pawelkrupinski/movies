package services.identity.agreement

import tools.costs.MeasuresPerformance
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, Dependency, ObservationReads, Question}

import scala.collection.mutable
import ratchets.testsupport.ThePoint.thePoint

/** The index of per-search filings ([[SearchFilings]], docs/design/search-filing-ids.md): which searches a document's
 *  filing names, which a receipt's coming to name them asks and files, and which it drops. */
class SearchFilingsSpec extends AnyFlatSpec with Matchers {
  import SearchFilingsSpec.*

  "a document's filing" should "name every search whose ask read it, a hit below the root and a shared suggestion list too, and no other" in {
    val world = new World
    world.ask(lalka, "q:lalka", "film:7")
    world.ask(imdb, "imdb:lalka", "find:tt1")
    world.ask(titled, "imdb:lalka", "imdbtitles:tt1")
    world.index.searchesReading("film:7") shouldBe Set(lalka)
    world.index.searchesReading("imdb:lalka") shouldBe Set(imdb, titled)
    world.index.searchesReading("find:tt1") shouldBe Set(imdb)
    world.index.searchesReading("film:8") shouldBe empty
    // asked again, it reads what its root holds now: the hit it no longer lists names it no more
    world.ask(lalka, "q:lalka", "film:9")
    thePoint {
      world.index.searchesReading("film:7") shouldBe empty
      world.index.searchesReading("film:9") shouldBe Set(lalka)
    }
  }

  "the index" should "ask once at an apply's start each search a receipt came to name that it never saw asked, and file it" in {
    val world = new World
    world.ask(lalka, "q:lalka")
    Seq(lalka, imdb, imdb).foreach(world.index.held)
    world.index.primed(AgreementStage.Apply.Later)
    world.primed.toSeq shouldBe Seq(imdb)
    // what its documents' filings were before the index knew them is unknown: filed, a receipt checked before read again
    world.filed.toSeq shouldBe Seq(imdb)
    world.index.searchesReading("primed:i:lalka") shouldBe Set(imdb)
  }

  // prod, 2026-12-01/02: a restart's stored receipts read searches the worker before it filed after its last apply
  it should "file at the stage's first apply every search a stored receipt names, asked already or not" in {
    val world = new World
    world.ask(lalka, "q:lalka")
    Seq(lalka, imdb).foreach(world.index.held)
    world.index.primed(AgreementStage.Apply.First)
    (world.primed.toSeq, world.filed.toSet) shouldBe ((Seq(imdb), Set(lalka, imdb)))
  }

  it should "drop at an apply's end a search released or no longer read, unless something still reads it" in {
    val world = new World
    world.ask(lalka, "q:lalka"); world.ask(imdb, "imdb:lalka")
    world.index.released(lalka); world.index.unread(Seq(imdb))
    world.index.pruned(_ == imdb)
    world.index.searchesReading("q:lalka") shouldBe empty
    world.index.searchesReading("imdb:lalka") shouldBe Set(imdb)
  }

  it should "drop a search the last apply's takes read and this one's did not, but not one it never named" in {
    val world = new World
    world.ask(lalka, "q:lalka"); world.ask(imdb, "imdb:lalka")
    world.index.unread(Seq(imdb))
    world.index.pruned(_ => false)
    world.index.searchesReading("imdb:lalka") shouldBe empty
    world.index.searchesReading("q:lalka") shouldBe Set(lalka)
  }

  it should "carry itself, and the changes it is put over, to the stage reading them" in {
    val world = new World
    val moved = Some(Set("q:lalka"))
    val over  = world.index.over(version => if version == 3L then moved else None)
    thePoint {
      (over.changedSince(3L), over.changedSince(4L), over.searchFilings.exists(_ eq world.index)) shouldBe ((moved, None, true))
    }
  }

  "a stage's apply" should "end by dropping the searches its takes no longer read from the index, and no other" in {
    val world = new World
    world.ask(lalka, "q:lalka"); world.ask(imdb, "imdb:lalka")
    val stage = PinnedStage(HeldFamilyAnswers.silent, services.identity.NoFilmLookups, new InMemoryAgreementVerdicts, changes = world.index.over(AnswerChanges.Unknown))
    stage.pipeline.closed(Seq(lalka))
    thePoint {
      (world.index.searchesReading("q:lalka"), world.index.searchesReading("imdb:lalka")) shouldBe ((Set.empty, Set(imdb)))
    }
  }

  /** The largest country's searches, each reading six documents. */
  private def countrySearches = {
    val films  = IndexedSeq.tabulate(10000)(i => s"tmdb_films:${100000 + i}")
    val random = new scala.util.Random(7)
    IndexedSeq.tabulate(7000) { i =>
      Question.Candidate(CandidateQuery.Title(s"title number $i")) -> (s"tmdb_queries:movie|en-GB|title number $i" +: Seq.fill(5)(films(random.nextInt(films.size))))
    }
  }

  // each read names its document afresh, as the store builds its key on every read: the index keeps one string a document
  private def filed(reads: ObservationReads, searches: Seq[(Question, Seq[String])]): Unit =
    searches.foreach { case (question, documents) => val reading = reads.reading(question); documents.foreach(document => reading(new String(document))) }

  it should "file the largest country's (document, search) pairs" in {
    val reads = new ObservationReads
    filed(reads, countrySearches)
    reads.keys should be > 15000
  }

  it should "hold the largest country's (document, search) pairs within its heap budget" taggedAs MeasuresPerformance in {
    val searches = countrySearches
    // What building it allocates on this thread bounds what it holds from above, and reads alike whatever else the test
    // JVM does meanwhile (a used-heap reading after collections did not: 3.6 MB alone, 6.7 MB beside the other specs)
    val bytes = tools.costs.AllocationMeter.medianFrom(warmups = 2, runs = 3)(new ObservationReads)(filed(_, searches))
    info(tools.costs.PerformanceBudgets.AgreementSearchIndexHeap.render(bytes))
    tools.costs.PerformanceBudgets.AgreementSearchIndexHeap.check(bytes)
  }
}

object SearchFilingsSpec {
  val lalka: CandidateQuery  = CandidateQuery.Title("lalka")
  val imdb: CandidateQuery   = CandidateQuery.Imdb("lalka")
  val titled: CandidateQuery = CandidateQuery.ImdbTitled("lalka")

  /** An index of its own, its primes and filings of a search itself kept. */
  final class World {
    val reads  = new ObservationReads
    val primed = mutable.ArrayBuffer.empty[CandidateQuery]
    val filed  = mutable.ArrayBuffer.empty[CandidateQuery]
    val index: SearchFilings = new SearchFilings(reads, query => { primed += query; ask(query, s"primed:${Dependency.queryId(query)}") }, filed += _)
    /** `query` asked, reading `documents`. */
    def ask(query: CandidateQuery, documents: String*): Unit = { val asked = reads.reading(Question.Candidate(query)); documents.foreach(asked) }
  }
}
