package services.identity
package adapters

import services.movies.ProjectedRows

import services.identityvenuepages.{IndexedVenuePageFacts, VenuePageDetails, VenuePageIndex}
import services.tmdb.FiledAnswerFeed
import services.venuepages.{EnrichDetailsWorkOf, EnrichDetailsTasks}
import models.{CinemaCityKinepolis, CinemaCityPoznanPlaza, KinoApollo, MovieRecord, Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.UptimeMonitor
import services.cinemas.FakeDetailEnricher
import services.cinemas.common.FilmDetail
import services.events.RecordingEventBus
import models.VenueDetailRead
import services.freshness.InMemoryFreshnessStore
import services.movies.{InMemoryMovieRepository, HydratedMovieCache}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.tasks.{DueWindow, Task}
import models.TaskType
import services.venuepages.{InMemoryVenuePageStore, VenuePage, VenuePageKey}
import tools.HttpStatusException

import java.time.{Instant, LocalDateTime}
import scala.concurrent.duration.*
import services.identity.vocabulary.ObservationReads
import services.identity.vocabulary.Answer
import services.identity.vocabulary.DetailFacts
import tools.SpecPool
import ratchets.testsupport.ThePoint.thePoint

/** The identity model's venue detail, read from venue_pages: a page answers once it is read there, and
 *  its read is announced; answers move only at the model's settle, which reports every one that moved. */
class VenuePageIndexSpec extends AnyFlatSpec with Matchers {

  private val clock = java.time.Clock.fixed(Instant.parse("2026-06-01T10:00:00Z"), java.time.ZoneOffset.UTC)
  private val Page  = "http://ref"
  private val Group = "kino-apollo"
  private val Full  = FilmDetail(director = Seq("Denis Villeneuve"), runtimeMinutes = Some(155), releaseYear = Some(2021),
    originalTitle = Some("Dune"), countries = Seq("US"), synopsis = Some("Sand."))

  private final class World(kept: Int = FiledAnswerFeed.Kept) {
    val pages    = new InMemoryVenuePageStore
    val reported = scala.collection.mutable.ArrayBuffer.empty[String]
    val feed     = new FiledAnswerFeed(kept)
    feed.subscribe(reported += _)
    val index    = new VenuePageIndex(pages, feed.publish)
    def store(group: String, page: String, outcome: VenuePage.Outcome): Unit = {
      pages.put(VenuePage(VenuePageKey(group, page), outcome, clock.instant())); index.pageRead(group, page)
    }
  }

  // The first settle reads the whole store; a page read and announced while that scan runs, past the
  // point the scan reached, must still be taken in by the next settle — not wiped with the scan's
  // own announcements, which left it a gap for good.
  "A page read while the first settle scans the store" should "be taken in by the next settle" in {
    val pages = new InMemoryVenuePageStore
    pages.put(VenuePage(VenuePageKey(Group, "http://a"), VenuePage.Read(Full), clock.instant()))
    val reported = scala.collection.mutable.ArrayBuffer.empty[String]
    var index: VenuePageIndex = null
    val scanning = new services.venuepages.ForwardingVenuePageStore(pages) {
      override def foreach(onPage: VenuePage => Unit): tools.ScanOutcome = {
        pages.foreach(onPage).isComplete shouldBe true
        // The scan has passed every page it will see; a reader writes and announces a new one now.
        pages.put(VenuePage(VenuePageKey(Group, Page), VenuePage.Read(Full), clock.instant()))
        index.pageRead(Group, Page)
        tools.ScanOutcome.complete
      }
    }
    index = new VenuePageIndex(scanning, reported += _)
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    index.settle()
    index.answer(enricher, Page) shouldBe None
    index.settle()
    thePoint {
      index.answer(enricher, Page) shouldBe Some(Some(Full))
      reported shouldBe Seq(VenuePageIndex.keyOf(Group, Page))
    }
  }

  // A settle whose page read throws (a Mongo timeout) fails the drain; the pages it had not read yet
  // must still be noted for the next settle — dropped, their answers stayed stale until announced again.
  "A settle whose page read fails" should "leave every page it did not take in for the next settle" in {
    val pages    = new InMemoryVenuePageStore
    val reported = scala.collection.mutable.ArrayBuffer.empty[String]
    var failing  = true
    val flaky = new services.venuepages.ForwardingVenuePageStore(pages) {
      override def get(key: VenuePageKey) = if failing then throw new IllegalStateException("timed out") else pages.get(key)
    }
    val index    = new VenuePageIndex(flaky, reported += _)
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    index.settle()                                                   // the baseline: an empty store
    Seq("http://a", "http://b").foreach { page =>
      pages.put(VenuePage(VenuePageKey(Group, page), VenuePage.Read(Full), clock.instant())); index.pageRead(Group, page)
    }
    an[IllegalStateException] should be thrownBy index.settle()
    failing = false
    index.settle()
    thePoint {
      index.answer(enricher, "http://a") shouldBe Some(Some(Full))
      index.answer(enricher, "http://b") shouldBe Some(Some(Full))
      reported.toSet shouldBe Set(VenuePageIndex.keyOf(Group, "http://a"), VenuePageIndex.keyOf(Group, "http://b"))
    }
  }

  // A failed read is not data: a first scan a Mongo error stopped short read as the whole store left
  // every page past the failure a gap until that page happened to be read again.
  "A first scan stopped short by a failed read" should "be scanned again at the next settle, reporting the pages it missed" in {
    val failing = firstScanStopsShort()
    val reported = scala.collection.mutable.ArrayBuffer.empty[String]
    val index    = new VenuePageIndex(failing, reported += _)
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    index.settle()
    index.answer(enricher, "http://b") shouldBe None
    index.settle()
    thePoint {
      index.answer(enricher, "http://b") shouldBe Some(Some(Full))
      reported.toSeq shouldBe Seq(VenuePageIndex.keyOf(Group, "http://b"))
    }
  }

  // A change wakes only the questions whose read began before its position (ObservationReads.changedBy): a page must
  // answer its new content by the time it is announced, or a read between the two would be excused holding the old one.
  "A page a rescan moved" should "answer its new content by the time it is announced" in {
    val failing = firstScanStopsShort()
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    val answered = scala.collection.mutable.ArrayBuffer.empty[Option[Option[FilmDetail]]]
    var index: VenuePageIndex = null
    index = new VenuePageIndex(failing, _ => answered += index.answer(enricher, "http://b"))
    index.settle()
    index.settle()
    answered.toSeq shouldBe Seq(Some(Some(Full)))
  }

  /** Pages a and b read into venue_pages, whose first scan fails after a: b is read only by the next. */
  private def firstScanStopsShort(): services.venuepages.ForwardingVenuePageStore = {
    val pages = new InMemoryVenuePageStore
    pages.put(VenuePage(VenuePageKey(Group, "http://a"), VenuePage.Read(Full), clock.instant()))
    pages.put(VenuePage(VenuePageKey(Group, "http://b"), VenuePage.Read(Full), clock.instant()))
    var failNextScan = true
    new services.venuepages.ForwardingVenuePageStore(pages) {
      override def foreach(onPage: VenuePage => Unit): tools.ScanOutcome =
        if failNextScan then { failNextScan = false; pages.get(VenuePageKey(Group, "http://a")).foreach(onPage); tools.ScanOutcome.of(whole = false, "scan fails on purpose") }
        else pages.foreach(onPage)
    }
  }

  "A venue page" should "be a gap until it is read into venue_pages" in {
    new World().index.answer(new FakeDetailEnricher(KinoApollo, Group), Page) shouldBe None
  }

  it should "answer what the page stated once read, and no detail once found gone" in {
    val world    = new World
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    world.index.settle()
    world.store(Group, Page, VenuePage.Read(Full)); world.index.settle()
    world.index.answer(enricher, Page) shouldBe Some(Some(Full))
    world.store(Group, Page, VenuePage.Gone(404)); world.index.settle()
    thePoint {
      world.index.answer(enricher, Page) shouldBe Some(None)
    }
  }

  it should "keep the answer the model was last told of until the next settle, and report then each page that moved" in {
    val world    = new World
    val enricher = new FakeDetailEnricher(KinoApollo, Group)
    world.store(Group, "http://arco", VenuePage.Read(Full))
    world.index.settle()
    world.reported shouldBe empty                                              // the first read is the baseline
    world.store(Group, Page, VenuePage.Read(Full))
    world.index.answer(enricher, Page) shouldBe None                           // announced, not yet settled
    world.index.settle()
    world.reported.toSeq shouldBe Seq(VenuePageIndex.keyOf(Group, Page))
    world.index.answer(enricher, Page) shouldBe Some(Some(Full))
    world.store(Group, Page, VenuePage.Read(Full)); world.index.settle()         // read again, unchanged: nothing to tell
    thePoint {
      world.reported.size shouldBe 1
    }
  }

  // A slot is built from its listing's page: the projection drafts again the listings whose page moved (prod PL
  // 2026-10-26: left to the hourly projection of the whole corpus, every one counted as drift).
  // Read off the one feed every input's change comes on (docs/design/identity-no-drift.md, "One dependency index"), as
  // the model and the agreement stage read theirs: no side set of the index's own.
  it should "tell the projection each venue page whose answer moved at a settle, once, off the feed the settle files it on" in {
    val world = new World
    val facts = new IndexedVenuePageFacts(Seq(new FakeDetailEnricher(KinoApollo, Group)), world.index, java.util.Locale.forLanguageTag("pl"), world.feed)
    world.store(Group, "http://arco", VenuePage.Read(Full))
    world.index.settle()
    facts.takeMoved() shouldBe Some(Nil)                                         // the baseline moves nothing
    world.store(Group, Page, VenuePage.Read(Full))
    facts.takeMoved() shouldBe Some(Nil)                                         // announced, not yet settled
    world.index.settle()
    facts.takeMoved() shouldBe Some(Seq(KinoApollo -> Page))
    facts.takeMoved() shouldBe Some(Nil)
    world.store(Group, Page, VenuePage.Read(Full)); world.index.settle()         // read again, unchanged
    facts.takeMoved() shouldBe Some(Nil)
    world.feed.publish(VenuePageIndex.keyOf("another-group", Page))              // another venue's page: none of these
    thePoint {
      facts.takeMoved() shouldBe Some(Nil)
    }
  }

  it should "say it cannot tell which pages moved once the feed dropped filings since the projection last asked" in {
    val world = new World(kept = 1)
    val facts = new IndexedVenuePageFacts(Seq(new FakeDetailEnricher(KinoApollo, Group)), world.index, java.util.Locale.forLanguageTag("pl"), world.feed)
    world.index.settle()
    Seq("http://a", "http://b").foreach(page => world.store(Group, page, VenuePage.Read(Full)))
    world.index.settle()
    facts.takeMoved() shouldBe None
    facts.takeMoved() shouldBe Some(Nil)
  }

  "An index asked before any settle" should "settle itself first, answering what the store holds" in {
    val world = new World
    world.store(Group, Page, VenuePage.Read(Full))
    world.index.answer(new FakeDetailEnricher(KinoApollo, Group), Page) shouldBe Some(Some(Full))
  }

  "A complete scan" should "leave an unannounced change of the store unread, settling nothing" in {
    val world = new World
    world.index.settle()
    world.pages.put(VenuePage(VenuePageKey(Group, Page), VenuePage.Read(Full), clock.instant()))   // not announced
    world.index.settle()
    world.index.answer(new FakeDetailEnricher(KinoApollo, Group), Page) shouldBe None
    world.reported shouldBe empty
  }

  "A venue page's key" should "name a page only when the page is not empty" in {
    VenuePageIndex.pageOf(VenuePageIndex.keyOf(Group, Page), Group) shouldBe Some(Page)
    VenuePageIndex.pageOf(VenuePageIndex.keyOf(Group, ""), Group) shouldBe None
  }

  private val Elsewhere = "flicks|UK"
  private def marketWide(group: String) = new services.cinemas.common.PageReader {
    def ownVenue = None
    def detailGroup = group
    def fetchFilmDetail(ref: String) = None
  }

  "The venues a moved page may be linked at" should "be its venue's own, or every named venue for a market-wide group" in {
    val world = new World
    val flicks = new services.cinemas.common.FlicksFilmPages(services.cinemas.common.FlicksMarket.UnitedKingdom, _root_.tools.StoredOnlyFetch,
      java.time.LocalDate.of(2026, 10, 1))
    val readers = Seq(new FakeDetailEnricher(KinoApollo, Group), new FakeDetailEnricher(CinemaCityPoznanPlaza, "cinema-city"), flicks, marketWide(Group))
    val facts = new IndexedVenuePageFacts(readers, world.index, java.util.Locale.forLanguageTag("pl"), world.feed)
    def moved(group: String): Option[Seq[(models.Cinema, String)]] = {
      facts.takeMoved()
      world.feed.publish(VenuePageIndex.keyOf(group, "p"))
      facts.takeMoved()
    }
    moved("cinema-city") shouldBe Some(Seq(CinemaCityPoznanPlaza -> "p"))
    moved(Elsewhere) shouldBe Some(Seq(KinoApollo -> "p", CinemaCityPoznanPlaza -> "p"))
    thePoint {
      moved(Group) shouldBe Some(Seq(KinoApollo -> "p", CinemaCityPoznanPlaza -> "p"))
    }
  }

  // Cinema City lists "Lalka" and "Ladies Night - Lalka" on one film row; their facts once shared one slot,
  // so neither could be told. By page, each answers its own.
  "Two pages of one chain" should "each answer their own page's facts" in {
    val world  = new World
    val plaza  = new FakeDetailEnricher(CinemaCityPoznanPlaza, "cinema-city")
    val lalka  = FilmDetail(director = Seq("Maciej Kawalski"), releaseYear = Some(2026))
    val dolly  = FilmDetail(director = Seq("Rod Blackhurst"), releaseYear = Some(2025))
    world.store("cinema-city", "http://cc/lalka", VenuePage.Read(lalka))
    world.store("cinema-city", "http://cc/ladies-night-lalka", VenuePage.Read(dolly))
    world.index.settle()
    world.index.answer(plaza, "http://cc/lalka") shouldBe Some(Some(lalka))
    world.index.answer(new FakeDetailEnricher(CinemaCityKinepolis, "cinema-city"), "http://cc/ladies-night-lalka") shouldBe Some(Some(dolly))
  }

  "The detail enrichment" should "make the page answer through venue_pages, and announce it" in {
    val world    = new World
    val enricher = new FakeDetailEnricher(KinoApollo, Group, Some(Full))
    val cache    = HydratedMovieCache.over(new InMemoryMovieRepository(normalizer = titleNormalizer))
    val key      = cache.keyOf("Dune", None)
    ProjectedRows.write(cache, key, MovieRecord(data = Map(titleNormalizer.slotKey(KinoApollo, "Dune") -> SourceData(
      title = Some("Dune"), filmUrl = Some(Page),
      showtimes = Seq(Showtime(LocalDateTime.of(2026, 6, 7, 18, 0), Some("https://book")))))))
    val bus = new RecordingEventBus
    def enrich(taskId: String, by: FakeDetailEnricher, page: String): services.tasks.HandlerOutcome =
      EnrichDetailsWorkOf(Map(Group -> by), cache, new InMemoryFreshnessStore, new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ()), bus, new DueWindow(6.hours),
        clock = clock, enrichmentLanguage = models.Country.Poland.language, pages = world.pages).handle(Task(taskId, TaskType.EnrichDetails, EnrichDetailsTasks.dedupKey(Group, key),
        EnrichDetailsTasks.payload(by, key, page), attempts = 1))
    enrich("id", enricher, Page)
    bus.published should contain (VenueDetailRead(Group, Page))
    world.index.pageRead(Group, Page); world.index.settle()
    world.index.answer(enricher, Page) shouldBe Some(Some(Full))

    val gone = new FakeDetailEnricher(KinoApollo, Group, failure = Some(new HttpStatusException(404, "GET", "http://gone", None)))
    enrich("id2", gone, "http://gone")
    world.index.pageRead(Group, "http://gone"); world.index.settle()
    thePoint {
      world.index.answer(gone, "http://gone") shouldBe Some(None)
    }
  }

  "The model's detail lookup" should "read the page's key and answer Unknown for an unread page, Known once read" in {
    val world    = new World
    val enricher = new FakeDetailEnricher(KinoApollo, Group, Some(Full))
    val reads    = new ObservationReads
    val lookups  = new services.identity.VenuePageLookups(VenuePageDetails.of(Seq(enricher), world.index, reads))
    val listing  = DuneAtKinoApollo.listing(Page)

    lookups.detail(listing) shouldBe Answer.Unknown
    world.store(Group, Page, VenuePage.Read(Full)); world.index.settle()
    thePoint {
      lookups.detail(listing) shouldBe
        Answer.Known(Some(DetailFacts(Some(2021), Seq("Denis Villeneuve"), Some(155), Some("Dune"), Seq("US"), Some("Sand."))))
      reads.changedBy(Seq(VenuePageIndex.keyOf(Group, Page))).details shouldBe Set(listing.key)
    }
  }

  // A gap is its own read's: the unread page's read fails (`LookupGap`), so it is Unknown whichever thread asks it and
  // whatever another read meets meanwhile -- no count of the gaps met on a thread decides it.
  it should "answer an unread page Unknown and a read one Known, asked side by side" in {
    val world    = new World
    val enricher = new FakeDetailEnricher(KinoApollo, Group, Some(Full))
    val lookups  = new services.identity.VenuePageLookups(VenuePageDetails.of(Seq(enricher), world.index))
    world.store(Group, Page, VenuePage.Read(Full)); world.index.settle()
    val (read, unread) = (DuneAtKinoApollo.listing(Page), DuneAtKinoApollo.listing("http://unread"))
    val pool = java.util.concurrent.Executors.newFixedThreadPool(2)
    SpecPool.shuttingDown(pool) {
      val answers = Seq.fill(20)(Seq(read, unread)).flatten.map(listing => pool.submit(() => listing -> lookups.detail(listing))).map(_.get)
      answers.collect { case (listing, answer) if listing eq unread => answer }.distinct shouldBe Seq(Answer.Unknown)
      answers.collect { case (listing, answer) if listing eq read => answer.isAnswered }.distinct shouldBe Seq(true)
    }
  }
}
