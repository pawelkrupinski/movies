package services.identity
package adapters

import services.identity.measures.{Film, Listing, ResolverDecision, TakeOutcome}
import services.identity.vocabulary.PosterQuestion

import services.identitymodel.{IdentityModelMetrics, IdentityModelService, ListingRetainer, ModelBatch, ModelInputGate}
import services.agreementasks.AgreementReadiness
import services.tmdb.{InMemoryTmdbDocuments, PendingListingStore, QuestionMemory, QuestionPolicies, RetainedListingStore}
import tools.{SpecPool, SpecTimeouts}

import models._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.LoneElement
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import java.time.LocalDateTime
import java.util.concurrent.Executors
import scala.concurrent.duration._
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, Question}
import services.identity.vocabulary.VoterFamily
import tools.ThePoint.thePoint

/** The model kept by the pipeline's events: venues' archived scrapes diffed into listings seen and
 *  gone, new observations mapped back to the questions that read them, a restart taking up what
 *  the store kept — after every drain, what a whole resolve of the listings held decides. */
class IdentityModelServiceSpec extends AnyFlatSpec with Matchers with LoneElement {

  private val normalizer  = SingleCountryNormalizer.titleNormalizer
  private val calibration = IdentityCalibration.resolver

  /** A film database whose every answer is read under a store key (`q:`, `f:`), named as its question's as the
   *  observation store's readers name them — and whose answers a test can change, as the fill does. */
  private final class Keyed(reads: ObservationReads) extends PagelessLookups {
    var titles: Map[String, Seq[Hit]] = Map(
      "lalka"   -> Seq(Hit(TmdbId(1), "Lalka", None, Some(1968), 10), Hit(TmdbId(2), "Lalka", None, Some(2025), 50)),
      "matilda" -> Seq(Hit(TmdbId(3), "Matilda", None, Some(1996), 20)))
    def candidates(query: CandidateQuery): Answer[Seq[Hit]] = {
      reads.reading(Question.Candidate(query))("q:" + query.sortKey)
      query match {
        case CandidateQuery.Title(text) => Answer.Known(titles.collect { case (word, hits) if normalizer.searchQuery(text).toLowerCase(java.util.Locale.ROOT).contains(word) => hits }.flatten.toSeq)
        case _                          => Answer.Known(Nil)
      }
    }
    def film(id: TmdbId): Answer[Option[Film]] = {
      reads.reading(Question.FilmRecord(id))(s"f:$id")
      Answer.Known(titles.values.flatten.find(_.tmdbId == id).map(hit => Film(hit.title, None, Nil, hit.year)))
    }
  }

  private def movie(cinema: Cinema, title: String, year: Option[Int] = None): CinemaMovie = OneShowing.of(cinema, title, year)

  /** The Lalka (2025) listing Multikino stops billing in [[World.lalkaLeavesMultikino]]. */
  private def keptLalka = ListingKey.of(Multikino, movie(Multikino, "Lalka", Some(2025)))

  private def listingKeysOf(service: IdentityModelService) = service.peek(10.seconds).get.listings.map(_.key).toSet

  /** What a case's metrics heard: each batch the model drained. */
  private final class BatchLog extends IdentityModelMetrics {
    val batches = scala.collection.mutable.ArrayBuffer.empty[ModelBatch]
    def batch(batch: ModelBatch): Unit = batches += batch
    def rebuilt(): Unit = ()
    def takeUpFailed(): Unit = ()
  }

  /** A service over `world`'s archive and lookups on a thread of its own, wired only as far as a case names. */
  private def serviceOver(world: World, clock: java.time.Clock = _root_.tools.SpecClock.Pinned,
                          metrics: IdentityModelMetrics = IdentityModelMetrics.Silent, batched: ModelBatch => Unit = _ => (),
                          pageWait: PageWait = PageWait.Never): IdentityModelService =
    new IdentityModelService(() => world.newResolver(), world.reads, () => listingsOf(world.scrapes), normalizer, 1.second,
      Executors.newSingleThreadScheduledExecutor(), metrics = metrics, batched = batched, pageWait = pageWait, clock = clock)

  /** The retained-listings store `held`, read through `order` and told of each deletion. */
  private final class RetainedStoreOver(held: RetainedListingStore.InMemory,
                                        order: Seq[ListingRetention.Departed] => Seq[ListingRetention.Departed] = identity,
                                        onDelete: Iterable[ListingKey] => Unit = _ => ()) extends RetainedListingStore {
    def read() = held.read().map(order)
    def update(departed: Seq[ListingRetention.Departed], released: Iterable[ListingKey], now: Long): Unit = held.update(departed, released, now)
    def replace(departed: Seq[ListingRetention.Departed], now: Long): Unit = held.replace(departed, now)
    def delete(keys: Iterable[ListingKey]): Unit = { onDelete(keys); held.delete(keys) }
  }

  private def multikinoListings(service: IdentityModelService) = service.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName)

  private def listingsOf(scrapes: Map[Cinema, Seq[CinemaMovie]]) =
    ModelRead.corpus(scrapes.toSeq, normalizer)

  private def decided(decisions: Seq[ResolverDecision]) = decisions.map(d => (d.listings, d.film)).toSet

  /** The families' store at the input gate's boundary: which titles' questions are answered, and what was asked. */
  private final class Families extends ListingReadiness {
    var unanswered = Set.empty[String]
    /** The questions an answer led to, by title: a title's search names films whose records the listing then waits on. */
    var ledTo      = Map.empty[String, Set[Question]]
    val asked      = scala.collection.mutable.ArrayBuffer.empty[Question]
    private def question(listing: Listing) = Question.Family(VoterFamily.Imdb, s"title|${listing.title}")
    /** The venue posters not hashed yet: a listing showing one waits on it, as the stage's `questionsOf` has it. */
    var unhashed   = Set.empty[String]
    def awaiting(listing: Listing): Set[Question] =
      (if (unanswered(listing.title)) Set(question(listing)) else Set.empty) ++ ledTo.getOrElse(listing.title, Set.empty) ++
        listing.poster.filter(unhashed).map(url => Question.Poster(PosterQuestion.Venue(url)))
    def ask(listing: Listing, questions: Set[Question]): Unit = asked ++= questions
  }

  private final class GateReports extends IdentityModelMetrics {
    var heldReports = Seq.empty[(Int, Double)]
    var promotions  = Seq.empty[(Seq[Double], IdentityModelMetrics.Phase)]
    def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = ()
    override def held(count: Int, oldestSeconds: Double): Unit = heldReports :+= (count -> oldestSeconds)
    override def promoted(heldSeconds: Seq[Double], phase: IdentityModelMetrics.Phase): Unit = promotions :+= (heldSeconds -> phase)
    var bounds = Seq.empty[Seq[Double]]
    override def bounded(heldSeconds: Seq[Double]): Unit = bounds :+= heldSeconds
    var retention = Seq.empty[(Int, Int, Int)]
    override def retention(present: Int, kept: Int, departed: Int): Unit = retention :+= ((present, kept, departed))
    var twinsDeleted = Seq.empty[(Int, IdentityModelMetrics.Phase)]
    override def twinsDeleted(count: Int, phase: IdentityModelMetrics.Phase): Unit = twinsDeleted :+= (count -> phase)
  }

  /** `world`, its services' woken drains run nowhere: the spec drains by hand alone, so no drain on a thread of its own races
   *  the spec's (a raced drain promoted at a drain what a take-up was to promote at boot). No `peek`: it asks the model's
   *  thread, which runs nothing here. */
  private def handDrained(world: World): World = {
    val clock = world.clockAt("2026-11-06T10:00:00Z")
    world.scheduler = () => new _root_.tools.ManualScheduler(clock)
    world
  }

  private final class World {
    val reads   = new ObservationReads
    val lookups = new Keyed(reads)
    val store   = new InMemoryIdentityModelStore
    /** The kept listings' store, which outlives a service as `identity_retained` outlives a worker. */
    var retained: RetainedListingStore = RetainedListingStore.InMemory()
    var scrapes = Map.empty[Cinema, Seq[CinemaMovie]]
    var pageWait: PageWait = PageWait.Never
    var clock: java.time.Clock = _root_.tools.SpecClock.Pinned
    /** The families' answers as the input gate reads them: a listing waits on one question per title not answered yet. */
    val families = new Families
    /** The gate's readiness: [[families]], or a spec's own -- the worker's [[AgreementReadiness]] over a question memory. */
    var readiness: ListingReadiness = families
    /** The held listings' store, which outlives a service as `identity_pending` outlives a worker. */
    var pendingStore: PendingListingStore = new PendingListingStore.InMemory
    var newWhilePending: IdentityModelService.NewWhilePending = IdentityModelService.NewWhilePending.Shown
    var retentionWindow: java.time.Duration = ListingRetention.DefaultMaxAge
    /** What the gate tells its metrics: the held count and oldest wait after each drain, and each promotion. */
    val gate = new GateReports
    /** Where a service's woken drains run: a thread of its own, or -- for a spec that drains by hand alone -- nowhere. */
    var scheduler: () => java.util.concurrent.ScheduledExecutorService = () => Executors.newSingleThreadScheduledExecutor()
    def service(): IdentityModelService = new IdentityModelService(
      () => newResolver(),
      reads, () => listingsOf(scrapes), normalizer, 1.second, scheduler(), pageWait = pageWait,
      clock = clock, retained = ListingRetainer.Settings(retained, window = retentionWindow),
      gate = ModelInputGate.Settings(readiness, pendingStore), newWhilePending = newWhilePending, metrics = gate)
    /** A fresh incremental resolver over the world's lookups (their asks tracked into its reads) and store. */
    def newResolver(): IncrementalResolver = new IncrementalResolver(new TrackedLookups(lookups, reads), normalizer, calibration, store = store)
    /** A service that has taken up its (empty) model. */
    def takenUp(): IdentityModelService = { val taken = service(); taken.takeUp(); taken }
    /** Multikino bills Lalka (2025) and Matilda and Helios bills Lalka, scraped into `service` and drained. */
    def scrapedAndDrained(service: IdentityModelService): Unit = {
      scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
      scrape(service, Helios, Seq(movie(Helios, "Lalka")))
      service.drain()
    }
    /** The world's clock, set to a fresh one standing at `instant`. */
    def clockAt(instant: String): _root_.tools.MutableClock = {
      val moving = new _root_.tools.MutableClock(java.time.Instant.parse(instant))
      clock = moving
      moving
    }
    /** [[scrapedAndDrained]], then Multikino bills Matilda only: Lalka's showtimes there end. */
    def lalkaLeavesMultikino(service: IdentityModelService): Unit = {
      scrapedAndDrained(service)
      scrape(service, Multikino, Seq(movie(Multikino, "Matilda")))
      service.drain()
    }
    /** After `days` more days, Helios bills Lalka again: a scrape the retention window is judged at. */
    def heliosRescrapedAfter(service: IdentityModelService, clock: _root_.tools.MutableClock, days: Long): Unit = {
      clock.advance(java.time.Duration.ofDays(days))
      scrape(service, Helios, Seq(movie(Helios, "Lalka")))
      service.drain()
    }
    /** Multikino bills Lalka (2025); then Lalka's family goes unanswered and a re-scrape bills it as 1968: that version is held at the gate. */
    def lalkaVersionHeld(service: IdentityModelService): Unit = {
      scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
      service.drain()
      families.unanswered = Set("Lalka")
      scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))
      service.drain()
    }
    def scrapeAndDrain(service: IdentityModelService, cinema: Cinema, films: Seq[CinemaMovie]): Unit = { scrape(service, cinema, films); service.drain() }
    def scrape(service: IdentityModelService, cinema: Cinema, films: Seq[CinemaMovie]): Unit = {
      scrapes += cinema -> films; service.venueScraped(cinema.displayName, ModelRead.corpus(Seq(cinema -> films), normalizer))
    }
    def expected: Set[(Set[ListingKey], Option[TmdbId])] =
      decided(IdentityResolver.resolve(listingsOf(scrapes), lookups, normalizer, ResolveInputs.Unpinned.copy(calibration = calibration)).decisions)
  }

  "the model service" should "decide as a whole resolve after each drain of venues' scrapes, and sweep a film a venue stopped listing" in {
    val world   = new World
    val service = world.takenUp()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka")))
    service.drain().map(_.venues) shouldBe Some(2)
    decided(service.peek(10.seconds).get.resolution.decisions) shouldBe world.expected

    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))           // Matilda no longer listed
    service.drain()
    thePoint {
      decided(service.peek(10.seconds).get.resolution.decisions) shouldBe world.expected
      service.peek(10.seconds).get.resolution.decisions.flatMap(_.film) should not contain 3
    }
  }

  it should "re-read exactly the questions a new observation answers" in {
    val world   = new World
    val service = world.takenUp()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Matilda")))
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka")))
    service.drain()
    world.lookups.titles += "matilda" -> Seq(Hit(TmdbId(4), "Matilda", None, Some(2022), 90))       // the fill filed a new answer
    val matilda = world.reads.changedBy(Seq("q:" + CandidateQuery.Title("Matilda").sortKey))
    service.observed("q:" + CandidateQuery.Title("Matilda").sortKey)
    val batch = service.drain()
    batch.map(_.observations) shouldBe Some(1)
    batch.map(_.familiesResolved) shouldBe Some(1)                                        // Matilda's family, not Lalka's
    decided(service.peek(10.seconds).get.resolution.decisions) shouldBe world.expected
    matilda.queries should not be empty
  }

  it should "take up after a restart what its store kept, and decide as before" in {
    val world = new World
    val first = world.takenUp()
    world.scrapedAndDrained(first)
    val again = world.takenUp()
    decided(again.peek(10.seconds).get.resolution.decisions) shouldBe world.expected
    again.drain() shouldBe None                                                           // nothing queued, nothing to do
  }

  // The owner's lifetime of identity facts (2026-10-30, ListingRetention): "Drop showings, keep movie details from all
  // cinemas data until there are no showtimes in any cinema in the country", "and update the details when it comes back".
  it should "keep a leaving listing's facts while another venue bills its title, update them when it comes back, and drop them with the last" in {
    val world   = new World
    val service = world.takenUp()
    def held(cinema: Cinema) = service.peek(10.seconds).get.resolution.decisions.flatMap(_.listings).filter(_.venue == cinema.displayName)
    def filmOf(cinema: Cinema) = service.peek(10.seconds).get.resolution.decisions.find(_.listings.exists(_.venue == cinema.displayName)).flatMap(_.film)
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka")))
    service.drain()
    filmOf(Helios) shouldBe Some(2)                                              // the dated listing's 2025 film
    world.scrape(service, Multikino, Nil)                                        // Multikino's run ends; Helios bills it still
    service.drain()
    held(Multikino) should not be empty                                          // its facts kept, its showings dropped
    filmOf(Helios) shouldBe Some(2)
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))  // back, its details changed
    service.drain()
    filmOf(Multikino) shouldBe Some(1)                                           // the current data wins, never the kept copy
    world.scrape(service, Multikino, Nil)
    world.scrape(service, Helios, Nil)                                           // no venue bills it: every fact goes
    service.drain()
    thePoint {
      held(Multikino) shouldBe empty
      held(Helios) shouldBe empty
    }
  }

  // A row's model input is production's: the listings billed AND the ones kept. A worker's restart, or a replay of a
  // recording (whose capture of the kept set is this store, seeded: ArchiveReplayWiring.recordedRetained), takes up
  // the kept ones too -- until no venue bills their title.
  it should "take up, after a restart, a listing whose showtimes ended while another venue bills its title, and drop it once none does" in {
    val world = new World
    val first = world.takenUp()
    world.lalkaLeavesMultikino(first)
    val again = world.service()                                                     // a deploy: the model taken up anew
    again.takeUp()
    def held(service: IdentityModelService) = service.peek(10.seconds).get.listings.map(_.key)
        held(again) should contain(keptLalka)                                                // Helios bills "Lalka": its facts stay
    again.peek(10.seconds).get.resolution.decisions.find(_.listings.exists(_.venue == Helios.displayName)).flatMap(_.film) shouldBe Some(2)
    world.scrape(again, Helios, Nil)                                                // no venue bills it any more
    again.drain()
    thePoint {
      held(again) should not contain keptLalka
      world.retained.read().get.map(_.listing.key) should contain(keptLalka)               // still an input: kept again if billed
    }
  }

  // R1, no stickiness (flip-unification design §7, retention as a pure function): the listings kept are a function of
  // the inputs -- the listings billed, and those that left with their last-seen facts -- never of the order the leaves
  // and arrivals came in. Multikino's "Lalka (2025)" leaving before Kinoteka bills "Lalka" kept nothing and stayed so;
  // Kinoteka first kept it. Every order now holds what a fresh take-up of the same inputs (the whole resolve) holds.
  it should "keep the same listings and decide the same whatever order the leaves and arrivals come in, as a fresh take-up does" in {
    val start  = Map[Cinema, Seq[CinemaMovie]](Multikino -> Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")),
      Helios -> Seq(movie(Helios, "Matilda"), movie(Helios, "Lalka")), Kinoteka -> Nil)
    val finish = Map[Cinema, Seq[CinemaMovie]](Multikino -> Seq(movie(Multikino, "Matilda")), Helios -> Seq(movie(Helios, "Matilda")),
      Kinoteka -> Seq(movie(Kinoteka, "Lalka")))
    def outcome(service: IdentityModelService) = {
      val model = service.peek(10.seconds).get
      (model.listings.map(_.key).toSet, decided(model.resolution.decisions))
    }
    val outcomes = start.keys.toSeq.permutations.map { order =>
      val world   = new World
      val service = world.takenUp()
      start.foreach { case (cinema, films) => world.scrape(service, cinema, films) }
      service.drain()
      order.foreach { cinema => world.scrape(service, cinema, finish(cinema)); service.drain() }
      val whole = world.service()                                    // a fresh take-up of the same inputs
      whole.takeUp()
      outcome(whole) shouldBe outcome(service)
      order.map(_.displayName) -> outcome(service)
    }.toSeq
        all(outcomes.map(_._2._1)) should contain(keptLalka)                   // Kinoteka bills "Lalka": Multikino's facts stay
    thePoint {
      outcomes.map(_._2).distinct.size shouldBe 1
    }
  }

  // The kept set's size beside the billed one, after every drain and take-up: what Grafana watches before a longer
  // retention bites (docs/design/identity-listing-retention.md, "Metrics"; DE kept 830 more listings a day of history).
  it should "report the listings billed, kept and departed after each drain and take-up" in {
    val world = new World
    val first = world.takenUp()
    world.scrapedAndDrained(first)
    world.gate.retention.last shouldBe ((3, 0, 0))
    world.scrape(first, Multikino, Seq(movie(Multikino, "Matilda")))                 // Lalka's showtimes at Multikino end
    first.drain()
    world.gate.retention.last shouldBe ((2, 1, 1))                                   // Helios bills "Lalka": Multikino's kept
    world.service().takeUp()                                                         // a take-up resumes the same
    thePoint {
      world.gate.retention.last shouldBe ((2, 1, 1))
    }
  }

  // The retention window is the worker's config (settings.IdentityRetentionWindow), counted from the departure against
  // Read once (CLAUDE.md): a drain and a take-up judge the gate, the departures and the history by ONE instant.
  it should "read the clock once a drain, and once a take-up" in {
    val world = new World
    val clock = world.clockAt("2026-11-06T10:00:00Z").movingEachReadBy(java.time.Duration.ofDays(1))
    val service = world.service()
    val beforeTakeUp = clock.readCount
    service.takeUp()
    clock.readCount - beforeTakeUp shouldBe 1
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
    val beforeDrain = clock.readCount
    service.drain()
    thePoint {
      clock.readCount - beforeDrain shouldBe 1
    }
  }

  // A reader's unit of work reads the clock once and hands it on: a peek at its instant reads none.
  it should "read no clock when peeked at its caller's instant" in {
    val world = new World
    val clock = world.clockAt("2026-11-06T10:00:00Z").movingEachReadBy(java.time.Duration.ofDays(1))
    val service = world.takenUp()
    val before = clock.readCount
    service.peek(10.seconds, 0L).isDefined shouldBe true
    clock.readCount shouldBe before
  }

  // the model's clock: a departed listing a billed one relates to stays an input inside it and goes past it, at a drain
  // and at a take-up alike (docs/design/identity-listing-retention.md).
  it should "keep a departed listing for the configured retention window from its departure, and no longer" in {
    val world = new World
    val clock = world.clockAt("2026-11-06T10:00:00Z")
    world.retentionWindow = java.time.Duration.ofDays(2)
    val first = world.takenUp()
    world.lalkaLeavesMultikino(first)
    listingKeysOf(first) should contain(keptLalka)
    world.heliosRescrapedAfter(first, clock, days = 1)
    listingKeysOf(first) should contain(keptLalka)                                                // a day: inside the window
    world.heliosRescrapedAfter(first, clock, days = 2)
    listingKeysOf(first) should not contain keptLalka                                             // three days: past it
    val again = world.takenUp()
    thePoint {
      listingKeysOf(again) should not contain keptLalka                                             // a take-up reads it alike
    }
  }

  // Unconfigured, the window is seven days (ListingRetention.DefaultMaxAge, the main session's choice of 2026-11-07): a
  // week after its departure a kept listing is still an input, eight days after it is not.
  it should "keep a departed listing for seven days by default" in {
    val world = new World
    val clock = world.clockAt("2026-11-06T10:00:00Z")
    val first = world.takenUp()
    world.lalkaLeavesMultikino(first)
    world.heliosRescrapedAfter(first, clock, days = 7)
    listingKeysOf(first) should contain(keptLalka)
    world.heliosRescrapedAfter(first, clock, days = 1)
    thePoint {
      listingKeysOf(first) should not contain keptLalka
    }
  }

  // A take-up asks every unread page of what it takes up, as `admit` asks a new listing's: a listing taken up -- billed
  // in the archive, or kept after its showtimes ended -- is decided Pending on its page, and nothing else asks for it.
  // Verify scrape recording #10 (US): kept Alamo Drafthouse listings no film row names held their families' takes
  // provisional at rest, their pages never asked, until the next day's re-scrape moved the families.
  it should "ask, at take-up, the unread venue page of every listing it takes up, billed or kept" in {
    val world = new World
    val first = world.takenUp()
    world.lalkaLeavesMultikino(first)
        val billed = ListingKey.of(Helios, movie(Helios, "Lalka"))
    val pages  = new Pages
    pages.unread   = Set(keptLalka, billed)
    world.pageWait = pages
    val again = world.service()                                                     // a deploy: the model taken up anew
    again.takeUp()
    again.peek(10.seconds).get.listings.map(_.key) should contain allOf (keptLalka, billed)
    pages.requested.toSet shouldBe Set(keptLalka, billed)
  }

  // Prod DE, 2026-11-06: 947 departed listings stored beside their own live twin -- the same venue's billing under another
  // key (SecondFeedFacts lending a bare Cineamo row kinoheld's page and year; a feed re-casing a title). Duplicates, not
  // departures: a take-up deletes them from the store, so neither the model nor the store holds both.
  private def bare(cinema: Cinema, title: String): CinemaMovie = movie(cinema, title).copy(filmUrl = None)

  it should "delete at take-up every stored departed listing its venue bills again under another key" in {
    val world   = new World
    world.scrapes = Map(Helios -> Seq(movie(Helios, "Lalka", Some(2026)), movie(Helios, "Matilda")))   // lent: a page, a year
    val twin    = listingsOf(Map(Helios -> Seq(bare(Helios, "Lalka"))))                              // as billed before: bare
    val other   = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Matilda", Some(1996)))))          // a real departure
    world.retained = RetainedListingStore.InMemory(Some(RetainedListingStore.undated(twin ++ other)))
    val service = world.takenUp()
    val held = service.peek(10.seconds).get.listings.map(_.key)
    held should not contain twin.head.key
    held should contain(other.head.key)
    world.retained.read().get.map(_.listing.key) shouldBe other.map(_.key)
  }

  it should "never store as departed a listing that leaves as its venue bills it under another key, nor keep the stored one" in {
    val world   = new World
    world.scrapes = Map(Helios -> Seq(bare(Helios, "Lalka")), Multikino -> Seq(movie(Multikino, "Lalka", Some(2025))))
    val service = world.takenUp()
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka", Some(2026))))                           // the lent billing
    service.drain()
    val bareKey = ListingKey.of(Helios, bare(Helios, "Lalka"))
    service.peek(10.seconds).get.listings.map(_.key) should not contain bareKey
    world.retained.read().getOrElse(Nil).map(_.listing.key) should not contain bareKey
  }

  // The store's delete is for a stored twin alone: a listing that leaves as its twin arrives was never written as departed,
  // so nothing of it is deleted -- not the archive's expired row of an earlier departure (identity_retained keeps every
  // listing) -- and the twins-deleted count counts only rows the store held.
  it should "delete from the store, and count, only the twins it holds: none for a listing leaving as its twin arrives" in {
    val world   = new World
    val deleted = scala.collection.mutable.ArrayBuffer.empty[ListingKey]
    val held    = RetainedListingStore.InMemory()
    world.retained = new RetainedStoreOver(held, onDelete = deleted ++= _)
    world.scrapes = Map(Helios -> Seq(bare(Helios, "Lalka"), movie(Helios, "Matilda")), Multikino -> Seq(movie(Multikino, "Lalka", Some(2025))))
    val service = world.takenUp()
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka", Some(2026)), movie(Helios, "Matilda")))  // re-keyed in one scrape
    service.drain()
    deleted shouldBe empty
    world.gate.twinsDeleted shouldBe empty

    world.scrape(service, Helios, Seq(movie(Helios, "Matilda")))                                      // the lent one departs
    service.drain()
    val lentKey = ListingKey.of(Helios, movie(Helios, "Lalka", Some(2026)))
    held.read().get.map(_.listing.key) should contain(lentKey)
    world.scrape(service, Helios, Seq(bare(Helios, "Lalka"), movie(Helios, "Matilda")))               // back bare: the stored twin goes
    service.drain()
    thePoint {
      deleted.toSeq shouldBe Seq(lentKey)
      world.gate.twinsDeleted shouldBe Seq(1 -> IdentityModelMetrics.Phase.Drain)
    }
  }

  // `identity_retained` reads in key order since the keyed store (2026-11-27; in its index's order before): the order a
  // take-up reads the departed listings in moves nothing. The kept set is a filter by title relation over sets
  // (ListingRetention.retained), and the model holds and resolves its listings by key.
  it should "take up the same model whatever order the store reads the departed listings in" in {
    def takenUp(order: Seq[ListingRetention.Departed] => Seq[ListingRetention.Departed]) = {
      val world  = new World
      world.scrapes = Map(Helios -> Seq(movie(Helios, "Lalka"), movie(Helios, "Matilda")))
      val stored = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Lalka 2D", Some(1968)),
        movie(Multikino, "Matilda", Some(1996)), movie(Multikino, "Matilda (napisy)"), movie(Multikino, "Pinokio"))))
      val held   = RetainedListingStore.InMemory(Some(RetainedListingStore.undated(stored)))
      world.retained = new RetainedStoreOver(held, order)
      val service = world.takenUp()
      val model = service.peek(10.seconds).get
      (model.listings.map(_.key).toSet, decided(model.resolution.decisions))
    }
    val inKeyOrder = takenUp(identity)
    inKeyOrder._1.count(_.venue == Multikino.displayName) should be >= 2       // kept listings resumed, Pinokio not
    takenUp(_.reverse) shouldBe inKeyOrder
    (1 to 5).foreach(seed => takenUp(scala.util.Random(seed).shuffle(_)) shouldBe inKeyOrder)
  }

  it should "resume no recorded kept listing whose title no venue bills" in {
    val world = new World
    world.scrapes = Map(Helios -> Seq(movie(Helios, "Matilda")))
    val stored  = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Lalka", Some(2025)))))
    world.retained = RetainedListingStore.InMemory(Some(RetainedListingStore.undated(stored)))   // written before 2026-11-03
    val service = world.takenUp()
    service.peek(10.seconds).get.listings.map(_.key.venue) shouldBe Seq(Helios.displayName)
    // migrated, not lost: dated to the take-up, an input a later "Lalka" keeps again
    world.retained.read().get.map(d => (d.listing.key, d.at)) shouldBe stored.map(_.key -> _root_.tools.SpecClock.Pinned.millis())
  }

  // A replay of a recording takes up its capture of the kept set on the harness's fixed day, months before the corpus's
  // next day, where the next-day row moves its clock. Dated to the take-up, every recorded listing aged past MaxAge at
  // that move and left its family: Verify scrape recording #11 (run 42034527957), US "Reservoir Dogs", "Cape Fear" and
  // "Play Misty for Me" lost the Pending a kept listing's unread page held, their own listings unchanged. Dated at the
  // recording (ProdRetained.departures), a day after it ages them by a day, as in production.
  it should "still hold a recorded kept listing a day after the recording, whatever day the replay took it up on" in {
    val world      = new World
    val recordedAt = java.time.Instant.parse("2026-11-05T03:38:04Z")
    val clock      = new _root_.tools.MutableClock(java.time.Instant.parse("2026-06-08T12:00:00Z"))
    world.clock    = clock
    world.scrapes  = Map(Helios -> Seq(movie(Helios, "Lalka")))
    val stored     = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Lalka", Some(2025)))))
    world.retained = RetainedListingStore.InMemory(Some(_root_.tools.ProdRetained.departures(stored, recordedAt)))
    val service    = world.service()
    service.takeUp()
        service.peek(10.seconds).get.listings.map(_.key) should contain(keptLalka)
    clock.setTo(recordedAt.plus(java.time.Duration.ofDays(1)))                      // the next day
    world.scrape(service, Helios, Seq(movie(Helios, "Lalka")))
    service.drain()
    thePoint {
      service.peek(10.seconds).get.listings.map(_.key) should contain(keptLalka)           // Helios still bills "Lalka"
    }
  }

  it should "forget, in the reads index, the questions of a film no venue lists any more" in {
    val world   = new World
    val service = world.takenUp()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka"), movie(Multikino, "Matilda")))
    service.drain()
    val before = world.reads.keys
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka")))                      // Matilda gone
    service.drain()
    world.reads.keys should be < before
    world.reads.changedBy(Seq("q:" + CandidateQuery.Title("Matilda").sortKey)).queries shouldBe empty
  }

  it should "report its families as soon as it has taken up its model, before any event" in {
    val world    = new World
    world.scrapes = Map(Multikino -> Seq(movie(Multikino, "Lalka"), movie(Multikino, "Matilda")))
    val reported = new BatchLog
    val service  = serviceOver(world, metrics = reported)
    service.takeUp()
    reported.batches.map(_.families) shouldBe Seq(2)
  }

  it should "tell whoever projects the model of each drain that moved something, and of no other" in {
    val world   = new World
    world.scrapes = Map(Multikino -> Seq(movie(Multikino, "Lalka")))
    val batches = scala.collection.mutable.ArrayBuffer.empty[ModelBatch]
    val service = serviceOver(world, batched = batches += _)
    service.takeUp()
    batches.clear()
    service.drain()
    batches shouldBe empty                                         // nothing queued
    service.venueScraped(Multikino.displayName, ModelRead.corpus(Seq(Multikino -> Seq(movie(Multikino, "Lalka"), movie(Multikino, "Matilda"))), normalizer))
    service.drain()
    thePoint {
      batches.loneElement.moved shouldBe true
    }
  }

  it should "report how large its families are: the largest, its busiest node, and none past a region" in {
    val world    = new World
    world.scrapes = Map(Multikino -> Seq(movie(Multikino, "Lalka"), movie(Multikino, "Matilda")), Helios -> Seq(movie(Helios, "Lalka")))
    val reported = new BatchLog
    val service  = serviceOver(world, metrics = reported)
    service.takeUp()
    val sizes = reported.batches.loneElement.sizes
    sizes.largest.map(_.listings) shouldBe Seq(2, 1)
    sizes.largest.head.busiest.map(_._2) shouldBe Seq(2)                                   // both Lalkas one node
    (sizes.largestListings, sizes.largestNodes, sizes.large) shouldBe ((2, 1, 0))
  }

  it should "drain nothing before it has taken up its model" in {
    val world   = new World
    val service = world.service()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka")))
    service.drain() shouldBe None
    service.takeUp()
    thePoint {
      service.drain().map(_.venues) shouldBe Some(1)
    }
  }

  // A worker's readiness waits on the take-up (the next workers roll out only once it settles), so
  // a take-up that FAILED must count as settled too, or one bad boot would hold every rollout.
  it should "say its take-up has settled once it finished, even when it failed" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val service   = new IdentityModelService(
      () => throw new IllegalStateException("store unreachable"),
      world.reads, () => Nil, normalizer, 1.hour, scheduler, clock = _root_.tools.SpecClock.Pinned)
    SpecPool.shuttingDown(scheduler) {
      service.takeUpSettled shouldBe false
      service.start()
      scheduler.submit((() => ()): Runnable).get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)   // behind the take-up
      thePoint { service.takeUpSettled shouldBe true }
    }
  }

  // The boot's projection waits on this signal, not a timer: every projection on scrapes waits for that first one, so a
  // take-up that failed must announce itself when its retry succeeds, and a failed one never.
  it should "announce each take-up that succeeded — a retried one too — and none that failed" in {
    val world   = new World
    val clock   = new tools.MutableClock(java.time.Instant.parse("2026-10-04T00:00:00Z"))
    var failing = true
    var announced = 0
    val service = new IdentityModelService(
      () => { if (failing) throw new IllegalStateException("store unreachable")
              world.newResolver() },
      world.reads, () => Nil, normalizer, 1.hour, Executors.newSingleThreadScheduledExecutor(), clock = clock,
      takenUp = () => announced += 1)
    service.tick(); service.takeUpSettled shouldBe false
    scala.util.Try(service.takeUp())
    announced shouldBe 0
    failing = false
    service.takeUp()
    thePoint {
      announced shouldBe 1
    }
  }

  // A shadow country's readers only peek, which never takes up: a failed take-up (a Mongo blip at boot)
  // left its model down until the next restart. The tick retries it, backing off 1, 2, 4 … 30 minutes.
  it should "retry a failed take-up on its tick, backing off to a cap, until one succeeds" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val clock     = new tools.MutableClock(java.time.Instant.parse("2026-10-03T00:00:00Z"))
    var failing   = true
    val attempts  = scala.collection.mutable.ArrayBuffer.empty[Long]
    val started   = clock.instant()
    var failures  = 0
    val service   = new IdentityModelService(
      () => {
        attempts += java.time.Duration.between(started, clock.instant()).toMinutes
        if (failing) throw new IllegalStateException("store unreachable")
        world.newResolver()
      },
      world.reads, () => Nil, normalizer, 1.hour, scheduler, clock = clock,
      metrics = new IdentityModelMetrics { def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = failures += 1 })
    SpecPool.shuttingDown(scheduler) {
      service.current(10.seconds) shouldBe None                   // the take-up, failed: tried once
      attempts.toSeq shouldBe Seq(0L)
      (1 to 125).foreach { _ => clock.advanceSeconds(60); service.tick() }
      attempts.toSeq.drop(1) shouldBe Seq(1L, 3L, 7L, 15L, 31L, 61L, 91L, 121L)
      service.peek(10.seconds) shouldBe None
      failures shouldBe attempts.size   // a model that is down shows on a dashboard, not only in its log

      failing = false
      (1 to 30).foreach { _ => clock.advanceSeconds(60); service.tick() }
      thePoint {
        service.peek(10.seconds) shouldBe defined
        attempts.last shouldBe 151L
      }
    }
  }

  // A reader that gave up (a projection's timeout behind a long take-up) must not leave its catch-up
  // queued on the model's thread: every refused projection would add another take-up and snapshot
  // there, run for nobody, each delaying the next reader further.
  it should "drop a reader's request that timed out before the model's thread reached it" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val built     = new java.util.concurrent.atomic.AtomicInteger()
    val service   = new IdentityModelService(
      () => { built.incrementAndGet(); world.newResolver() },
      world.reads, () => Nil, normalizer, 1.hour, scheduler, clock = _root_.tools.SpecClock.Pinned)
    val release = new java.util.concurrent.CountDownLatch(1)
    SpecPool.shuttingDown(scheduler) {
      scheduler.execute(() => release.await())                  // the model's thread, busy (a take-up)
      service.current(50.millis) shouldBe None
      release.countDown()
      scheduler.submit((() => ()): Runnable).get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
      thePoint { built.get shouldBe 0 }
    }
  }

  // A failed take-up is retried by the tick alone, on its backoff: a reader's take-up that failed used
  // to be taken up again at once as a "rebuild", and every later reader tried once more — each refused
  // projection held the model's thread for full take-ups (117–259 s each on US) with nothing to drain.
  it should "try a reader's take-up once when it fails, and leave its retry to the tick's backoff" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val built     = new java.util.concurrent.atomic.AtomicInteger()
    val service   = new IdentityModelService(
      () => { built.incrementAndGet(); throw new IllegalStateException("store unreachable") },
      world.reads, () => Nil, normalizer, 1.hour, scheduler, clock = _root_.tools.SpecClock.Pinned)
    SpecPool.shuttingDown(scheduler) {
      service.current(10.seconds) shouldBe None
      built.get shouldBe 1
      service.current(10.seconds) shouldBe None
      thePoint { built.get shouldBe 1 }
    }
  }

  // A settle of announced venue pages that fails (one page's read timing out) touches no engine state, and
  // leaves its pages noted for the next settle: rebuilding the whole model over it (minutes on US) was waste.
  it should "go on draining past a failed page settle, without rebuilding the model" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val built     = new java.util.concurrent.atomic.AtomicInteger()
    var settles   = 0
    val service   = new IdentityModelService(
      () => { built.incrementAndGet(); world.newResolver() },
      world.reads, () => listingsOf(world.scrapes), normalizer, 1.hour, scheduler,
      beforeDrain = () => { settles += 1; if (settles == 1) throw new IllegalStateException("venue_pages read timed out") }, clock = _root_.tools.SpecClock.Pinned)
    SpecPool.shuttingDown(scheduler) {
      service.takeUp()
      world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
      service.tick()
      built.get shouldBe 1
      settles shouldBe 1
      decided(service.peek(10.seconds).get.resolution.decisions) shouldBe world.expected
    }
  }

  // A drain that throws part-way leaves the engine half-updated: the model is rebuilt from its store, over the archive's
  // listings — the scrape the failed drain had dequeued included — and counted; a rebuild that fails too leaves the model
  // down for the tick's backoff, never a half-updated engine serving.
  it should "rebuild the model from its store when a drain fails, and go down for the backoff when the rebuild fails too" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val built     = new java.util.concurrent.atomic.AtomicInteger()
    var rebuilds  = 0
    var downs     = 0
    var brokenAt  = Set.empty[Int]   // which take-ups (1-based) throw
    var drainFail = false
    val failingPages = new PageWait {
      def awaiting(listing: Listing): Boolean = if (drainFail) { drainFail = false; throw new IllegalStateException("drain broke") } else false
      def request(listing: Listing): Unit = ()
    }
    val service = new IdentityModelService(
      () => { val n = built.incrementAndGet(); if (brokenAt(n)) throw new IllegalStateException("store unreachable")
              world.newResolver() },
      world.reads, () => listingsOf(world.scrapes), normalizer, 1.hour, scheduler, pageWait = failingPages,
      metrics = new IdentityModelMetrics { def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = rebuilds += 1; def takeUpFailed(): Unit = downs += 1 },
      clock = _root_.tools.SpecClock.Pinned)
    SpecPool.shuttingDown(scheduler) {
      service.takeUp()
      drainFail = true
      world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
      service.tick()
      (built.get, rebuilds, downs) shouldBe ((2, 1, 0))
      decided(service.peek(10.seconds).get.resolution.decisions) shouldBe world.expected // the dequeued scrape is in

      brokenAt = Set(3); drainFail = true
      world.scrape(service, Helios, Seq(movie(Helios, "Lalka", Some(2025))))
      service.tick()
      thePoint {
        (built.get, rebuilds, downs) shouldBe ((3, 2, 1))
        service.peek(10.seconds) shouldBe None
      }
    }
  }

  // ── a new listing's venue page is asked for, and the listing decided meanwhile (a cut-over country) ────────

  /** Which listings' pages are unread, and the pages asked for: what a cut-over country's VenuePageWait
   *  answers from venue_pages and the task queue. */
  private final class Pages extends PageWait {
    var unread    = Set.empty[ListingKey]
    val requested = scala.collection.mutable.ArrayBuffer.empty[ListingKey]
    def awaiting(listing: Listing): Boolean = unread(listing.key)
    def request(listing: Listing): Unit = { requested += listing.key; () }
  }
  private def ticking = new tools.MutableClock(java.time.Instant.parse("2026-10-01T10:00:00Z"))
  private def paging(world: World, pages: Pages, clock: java.time.Clock) = serviceOver(world, pageWait = pages, clock = clock)
  /** An empty world, the pages it is told to ask for, a moving clock, and the service over them taken up. */
  private def pagingFromTakeUp(): (World, Pages, _root_.tools.MutableClock, IdentityModelService) = {
    val (world, pages, clock) = (new World, new Pages, ticking)
    val service = paging(world, pages, clock)
    service.takeUp()
    (world, pages, clock, service)
  }
  private def held(service: IdentityModelService) = service.peek(10.seconds).get.resolution.decisions.flatMap(_.listings).toSet

  // Step 6 (the owner, 2026-10-31): decide from the inputs as they stand. A new listing waited out of the model for its
  // page up to an hour, shown with no film meanwhile; it is taken in at once, its page asked for once.
  "a new listing whose venue page is unread" should "be taken in at once, its page asked for once" in {
    val (world, pages, _, service) = pagingFromTakeUp()
    val lalka = movie(Multikino, "Lalka", Some(2025))
    pages.unread = listingsOf(Map(Multikino -> Seq(lalka))).map(_.key).toSet
    world.scrape(service, Multikino, Seq(lalka))
    service.drain()
    held(service) shouldBe pages.unread
    pages.requested.toSeq shouldBe pages.unread.toSeq
    world.scrape(service, Multikino, Seq(lalka))
    service.drain()
    thePoint {
      pages.requested.size shouldBe 1                                      // asked once, not every drain
    }
  }

  it should "not have its page asked for again once the model holds it, and leave with its venue's listing" in {
    val (world, pages, _, service) = pagingFromTakeUp()
    val lalka   = movie(Multikino, "Lalka", Some(2025))
    val matilda = movie(Multikino, "Matilda")
    world.scrape(service, Multikino, Seq(lalka))
    service.drain()
    val lalkaKey = listingsOf(Map(Multikino -> Seq(lalka))).map(_.key).toSet
    held(service) shouldBe lalkaKey
    // Its page is re-asked later (a refresh): the model keeps it, and asks only the newcomer's page.
    pages.unread = listingsOf(Map(Multikino -> Seq(lalka, matilda))).map(_.key).toSet
    world.scrape(service, Multikino, Seq(lalka, matilda))
    service.drain()
    held(service) shouldBe pages.unread
    pages.requested.toSet shouldBe pages.unread -- lalkaKey
    // Matilda leaves before its page is read: it goes as any listing its venue stops billing.
    world.scrape(service, Multikino, Seq(lalka))
    service.drain()
    pages.unread = Set.empty
    service.drain()
    thePoint {
      held(service) shouldBe lalkaKey
    }
  }

  it should "drain a moment after an event, a burst together within its cap, and never between events" in {
    // No period: the model is woken by what it queues. A burst of scrapes is one batch, as the fixed period batched it; an
    // event alone is taken in seconds later; with nothing arriving, nothing runs.
    val world   = new World
    world.scrapes = Map(Multikino -> Seq(movie(Multikino, "Lalka")))
    val clock   = new _root_.tools.MutableClock(java.time.Instant.parse("2026-10-04T20:00:00Z"))
    val manual  = new _root_.tools.ManualScheduler(clock)
    val batches = scala.collection.mutable.ArrayBuffer.empty[ModelBatch]
    val service = new IdentityModelService(
      () => world.newResolver(),
      world.reads, () => listingsOf(world.scrapes), normalizer, 10.seconds, manual, batched = batches += _, clock = clock)
    service.start(); manual.runDue()                                // take-up
    batches.clear()
    manual.advance(java.time.Duration.ofHours(1))
    batches shouldBe empty                                          // nothing arrived: nothing ran
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka"), movie(Multikino, "Matilda")))
    manual.advance(java.time.Duration.ofMillis(1999))
    batches shouldBe empty
    manual.advance(java.time.Duration.ofMillis(1))
    batches.loneElement.venues shouldBe 1                           // 2 s after it
    batches.clear()
    (1 to 8).foreach { i =>                                         // a burst, an event every 1.5 s for 12 s
      world.scrape(service, Helios, Seq(movie(Helios, s"Film $i")))
      manual.advance(java.time.Duration.ofMillis(1500))
    }
    batches.size shouldBe 1                                         // the 10 s cap, then the rest after the burst
    manual.advance(java.time.Duration.ofSeconds(2))
    thePoint {
      batches.size shouldBe 2
    }
  }

  "the model's input gate" should "keep a re-scraped listing's last ready version until its own questions are answered, then take its new one in with no new scrape" in {
    // docs/design/identity-structural-fixes.md fix 1: a version is taken in once its questions are answered, never decided
    // on an answer still coming (the two-step write: a model "no film" written, the late answer restoring it)
    val world   = new World
    val service = world.takenUp()
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    def multikino = multikinoListings(service)
    multikino.loneElement.year shouldBe Some(2025)
    world.families.unanswered = Set("Lalka")
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))    // its facts moved, its questions open
    service.drain()
    multikino.loneElement.year shouldBe Some(2025)                                    // the ready version stands
    world.families.asked.toSet shouldBe Set(Question.Family(VoterFamily.Imdb, "title|Lalka"))
    world.families.unanswered = Set.empty                                             // the answer filed
    service.drain()
    thePoint {
      multikino.loneElement.year shouldBe Some(1968)
      world.pendingStore.read() shouldBe empty
    }
  }

  // Prod 2026-11-11 23:44 (image 4061cc3, Odeon's posters new): "Odeon Liverpool Switch Island | Disco" re-published with
  // its first poster, equal to the version the model held but for it (the poster is outside Listing's equality), so the
  // gate let it straight in; the agreement read the unhashed poster, waited on it, and its cluster's six listings were served
  // the model's "no film" until the poster's filing 3 s later restored the fill (UK "Disco" x5, "Touché" x5). The owner:
  // "they shouldn't disappear, they should stay the same until all is resolved for the new one".
  it should "keep the version it holds of a listing re-published with only a new poster until that poster is hashed" in {
    val world   = new World
    val service = world.takenUp()
    val poster  = "https://vwc.odeon.co.uk/CDN/media/entity/get/FilmPosterGraphic/HO00009798?width=480"
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    def multikino = multikinoListings(service)
    multikino.loneElement.poster shouldBe None
    world.families.unhashed = Set(poster)
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)).copy(posterUrl = Some(poster))))
    service.drain()
    multikino.loneElement.poster shouldBe None                                   // the version it holds stands
    world.families.asked.toSet shouldBe Set(Question.Poster(PosterQuestion.Venue(poster)))
    world.pendingStore.read().map(_.key) shouldBe multikino.map(_.key)          // held across a restart too
    world.families.unhashed = Set.empty                                          // the poster hashed
    service.drain()
    thePoint {
      multikino.loneElement.poster shouldBe Some(poster)                           // taken in on the filing, no new scrape
      world.pendingStore.read() shouldBe empty
    }
  }

  /** Multikino's "Lalka" taken in with no poster, then re-published with `poster` alone. */
  private def republishLalkaWith(poster: String, world: World, service: IdentityModelService): Unit = {
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)).copy(posterUrl = Some(poster))))
    service.drain()
  }

  it should "take a listing re-published with only a new poster in at once when that poster is hashed already" in {
    val world   = new World
    val service = world.takenUp()
    republishLalkaWith("https://example.org/p.jpg", world, service)
    multikinoPoster(service) shouldBe Some("https://example.org/p.jpg")
    world.families.asked shouldBe empty
    world.pendingStore.read() shouldBe empty
  }

  /** The worker's own readiness over a listing's venue poster, as `IdentityProjectionWiring` builds it: the question
   *  memory's record of each ask, a poster a question until it is filed (hashed, or known gone), and the queue -- which
   *  queues only what is past the wait a failed ask left it ([[AgreementQuestions.enqueue]]) -- recorded. */
  private final class PosterAsks(clock: java.time.Clock) {
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    var filed  = Set.empty[String]
    val queued = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    val readiness = new AgreementReadiness(
      listing => listing.poster.filterNot(filed).map(url => Question.Poster(PosterQuestion.Venue(url))).toSet,
      memory.admits, questions => { val due = memory.due(questions, clock.instant()); if (due.nonEmpty) queued += due }, retrying = memory.attempted)
  }

  /** `world` gating on [[PosterAsks]], its clock movable, and Multikino's "Lalka" taken in with no poster, then re-published
   *  with `poster` alone: held on it, the version the model holds served. */
  private def republishedWithPoster(poster: String): (World, IdentityModelService, PosterAsks, _root_.tools.MutableClock) = {
    val world = new World
    val clock = world.clockAt("2026-11-13T10:00:00Z")
    val asks  = new PosterAsks(clock)
    world.readiness = asks.readiness
    val service = world.takenUp()
    republishLalkaWith(poster, world, service)
    (world, service, asks, clock)
  }
  private def multikinoPoster(service: IdentityModelService) =
    service.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.poster
  private def venuePoster(url: String): Question = Question.Poster(PosterQuestion.Venue(url))

  // The owner, 2026-11-13 ("yes" to: should a listing whose replacement poster fails to download stay held until a retry
  // succeeds, within the 10-minute cap?): a failed fetch was an attempt the gate took the listing in on, so it was decided
  // as if it had no poster -- for a poster replacing an old one, a take that could move for the minutes until the retry.
  it should "keep holding a listing whose new poster failed to download, ask it again once its backoff ends, and take it in once hashed" in {
    val poster = "https://example.org/new-poster.jpg"
    val (world, service, asks, clock) = republishedWithPoster(poster)
    multikinoPoster(service) shouldBe None                                       // held on the poster
    asks.queued.toSeq shouldBe Seq(Set(venuePoster(poster)))
    asks.memory.failed(Seq(venuePoster(poster)), world.clock.instant())                                 // its fetch failed (a 5xx, a timeout)
    service.drain()
    multikinoPoster(service) shouldBe None                                       // still held: the version it holds stands
    world.pendingStore.read().map(_.key) shouldBe Seq(service.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.key)
    asks.queued.size shouldBe 1                                                  // inside its backoff: not asked again yet
    clock.advance(java.time.Duration.ofMillis(QuestionPolicies.FirstFailureWait.toMillis).plusSeconds(1))
    service.drain()
    multikinoPoster(service) shouldBe None
    // its backoff over: asked again -- at each drain until the retry's outcome is filed (a woken drain may run one more)
    asks.queued.size should be >= 2
    asks.queued.toSet shouldBe Set(Set(venuePoster(poster)))
    asks.filed = Set(poster); asks.memory.answered(Seq(venuePoster(poster)), world.clock.instant())     // the retry hashed it
    service.drain()
    thePoint {
      multikinoPoster(service) shouldBe Some(poster)                               // taken in on the filing
      world.pendingStore.read() shouldBe empty
      world.gate.bounds shouldBe empty
    }
  }

  it should "hold a listing new to the model on its own poster's failed download too, until the poster is hashed" in {
    val world = new World
    val clock = world.clockAt("2026-11-13T10:00:00Z")
    val asks  = new PosterAsks(clock)
    world.readiness = asks.readiness
    val service = world.takenUp()
    val poster = "https://example.org/first-poster.jpg"
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)).copy(posterUrl = Some(poster))))
    service.drain()
    asks.memory.failed(Seq(venuePoster(poster)), world.clock.instant())
    service.drain()
    world.pendingStore.read().map(_.key.rawTitle) shouldBe Seq("Lalka")          // held, shown on its own at most
    asks.filed = Set(poster); asks.memory.answered(Seq(venuePoster(poster)), world.clock.instant())
    service.drain()
    thePoint {
      world.pendingStore.read() shouldBe empty
      multikinoPoster(service) shouldBe Some(poster)
    }
  }

  it should "take a listing held on a poster that keeps failing in at the bound, and count it" in {
    val poster = "https://example.org/flaky.jpg"
    val (world, service, asks, clock) = republishedWithPoster(poster)
    asks.memory.failed(Seq(venuePoster(poster)), world.clock.instant())
    service.drain()
    multikinoPoster(service) shouldBe None
    clock.advance(ModelInputGate.MaxHold.plusSeconds(1))
    service.drain()
    thePoint {
      multikinoPoster(service) shouldBe Some(poster)                               // decided on what is known
      world.gate.bounds.map(_.size) shouldBe Seq(1)
      world.pendingStore.read() shouldBe empty
    }
  }

  it should "take a listing in at once on a poster known gone or given up on: a broken link holds no re-publish" in {
    Seq("filed unread", "given up on").foreach { outcome => withClue(outcome) {
      val poster = s"https://example.org/${outcome.replace(' ', '-')}.jpg"
      val (world, service, asks, _) = republishedWithPoster(poster)
      outcome match {
        // its link fetches nothing (a 404), the origin refused it, no decoder reads it: answered, filed with no hash
        case "filed unread" => asks.memory.answered(Seq(venuePoster(poster)), world.clock.instant())
        // failed its give-up count in a row
        case _ => (1 to QuestionPolicies.PosterGiveUpAttempts).foreach(_ => asks.memory.failed(Seq(venuePoster(poster)), world.clock.instant()))
      }
      service.drain()
      multikinoPoster(service) shouldBe Some(poster)
      world.pendingStore.read() shouldBe empty
      world.gate.bounds shouldBe empty
    } }
  }

  it should "name a held listing in its log lines by venue and title, with no NUL a log reader takes for binary" in {
    val key = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Lalka", Some(2025))))).head.key
    ModelInputGate.described(key) shouldBe s"${Multikino.displayName} | Lalka"
    ModelInputGate.described(key) should not include "\u0000"
  }

  it should "ask, ahead, the questions a held listing's answers led to, never leaving them to the agreement's queue" in {
    // Prod, image 5ec9cf7 (2026-11-06 13:16-13:30Z): DE and US held listings were taken in only by the 10-minute bound
    // while their first questions were answered -- a title's search answered names films whose records the listing then
    // waits on, and those were never asked ahead
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.families.unanswered = Set("Lalka")
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    val record = Question.Family(VoterFamily.Imdb, "record|tt0063215")
    world.families.unanswered = Set.empty; world.families.ledTo = Map("Lalka" -> Set(record))  // the search filed, a record named
    service.drain()
    world.families.asked.toSeq shouldBe Seq(Question.Family(VoterFamily.Imdb, "title|Lalka"), record)
    service.drain()
    thePoint {
      world.families.asked.count(_ == record) shouldBe 1                                            // asked once, not each drain
    }
  }

  it should "show a listing new to the model on its own, Pending on its questions, never joining another's decision -- or not at all" in {
    IdentityModelService.NewWhilePending.values.foreach { choice =>
      val world   = new World
      world.newWhilePending = choice
      val service = world.takenUp()
      world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
      service.drain()
      world.families.unanswered = Set("Lalka")
      world.scrape(service, Helios, Seq(movie(Helios, "Lalka")))
      service.drain()
      val snapshot = service.peek(10.seconds).get
      val helios   = snapshot.resolution.decisions.filter(_.members.exists(_.venue == Helios.displayName))
      if (choice == IdentityModelService.NewWhilePending.Shown) {
        helios.loneElement.members.loneElement.venue shouldBe Helios.displayName
        helios.loneElement.outcome shouldBe a[TakeOutcome.Pending]
      } else helios shouldBe empty
      snapshot.resolution.decisions.filter(_.members.exists(_.venue == Multikino.displayName)).loneElement.members should have size 1
    }
  }

  it should "survive a restart: a version held when the worker stops is held again at boot, its questions asked again, and taken in once answered, with no new scrape" in {
    val world = new World
    val first = world.takenUp()
    world.lalkaVersionHeld(first)
    world.pendingStore.read().loneElement.ready.flatMap(_.year) shouldBe Some(2025)
    // the worker stops mid-wait: a new service over the same archive and stores
    world.families.asked.clear()
    val again = world.takenUp()
    def multikino = again.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName)
    multikino.loneElement.year shouldBe Some(2025)
    world.families.asked.toSet shouldBe Set(Question.Family(VoterFamily.Imdb, "title|Lalka"))   // asked again
    world.families.unanswered = Set.empty
    again.drain()
    multikino.loneElement.year shouldBe Some(1968)
    world.pendingStore.read() shouldBe empty
    // a take-up after the promotion reads the same: nothing held, nothing taken twice
    val third = world.takenUp()
    thePoint {
      third.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.year shouldBe Some(1968)
    }
  }

  it should "write again a held listing whose row a failed write lost, so a restart still holds it" in {
    // identity_pending's write failing once (a Mongo blip) left the hold unwritten for good: rows are written as a hold's
    // ready version moves, and it had not -- a restart then took the unready version in at once
    val world = new World
    val failNext = new java.util.concurrent.atomic.AtomicBoolean(false)
    val store = world.pendingStore
    world.pendingStore = new PendingListingStore {
      def read(): Seq[PendingListingStore.Pending] = store.read()
      def update(pending: Seq[PendingListingStore.Pending], released: Iterable[ListingKey]): Unit =
        if (failNext.getAndSet(false)) throw new RuntimeException("write timed out") else store.update(pending, released)
    }
    val first = world.takenUp()
    world.scrape(first, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    first.drain()
    world.families.unanswered = Set("Lalka")
    failNext.set(true)
    world.scrape(first, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))
    // a failure the gate retries by itself at the next drain is a WARN: nobody has to act
    val logged = tools.LogCapture.thisThread(classOf[services.identitymodel.ModelInputGate].getName) { first.drain() }
    logged.filter(_.getFormattedMessage.contains("could not be written")).map(_.getLevel) shouldBe Seq(ch.qos.logback.classic.Level.WARN)
    store.read() shouldBe empty                                                       // the write failed
    first.drain()                                                                     // nothing moved: written again
    store.read().loneElement.ready.flatMap(_.year) shouldBe Some(2025)
    val again = world.takenUp()
    thePoint {
      again.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.year shouldBe Some(2025)
    }
  }

  it should "log a held-listing write that keeps failing at ERROR once, after its WARNs, so a stuck store reaches the alert" in {
    val world = handDrained(new World)
    val clock = world.clock.asInstanceOf[_root_.tools.MutableClock]
    world.pendingStore = new PendingListingStore {
      def read(): Seq[PendingListingStore.Pending] = Nil
      def update(pending: Seq[PendingListingStore.Pending], released: Iterable[ListingKey]): Unit = throw new RuntimeException("store down")
    }
    val service = world.takenUp()
    world.families.unanswered = Set("Lalka")
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))
    val step = _root_.tools.FailureRun.GiveUpAfterMillis / (_root_.tools.FailureRun.GiveUpAfterFailures - 1)
    val logged = tools.LogCapture.thisThread(classOf[services.identitymodel.ModelInputGate].getName) {
      (1 to _root_.tools.FailureRun.GiveUpAfterFailures + 2).foreach { _ => service.drain(); clock.advanceMillis(step) }
    }
    import ch.qos.logback.classic.Level
    logged.filter(_.getFormattedMessage.contains("could not be written")).map(_.getLevel) shouldBe
      Seq.fill(_root_.tools.FailureRun.GiveUpAfterFailures - 1)(Level.WARN) ++ Seq(Level.ERROR, Level.WARN, Level.WARN)
  }

  it should "promote at boot a version whose answers were filed while the worker was down" in {
    val world = new World
    val first = world.takenUp()
    world.lalkaVersionHeld(first)
    world.families.unanswered = Set.empty                                             // answered while down
    val again = world.takenUp()
    again.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.year shouldBe Some(1968)
    world.pendingStore.read() shouldBe empty
  }

  it should "tell its metrics how many it holds, how long the oldest waited, and how long each promoted one waited, at boot too" in {
    // nothing replays the gate, so these are all that see it stuck (IdentityInputGateStuck)
    val world = handDrained(new World)
    val clock = world.clock.asInstanceOf[_root_.tools.MutableClock]
    val first = world.takenUp()
    world.lalkaVersionHeld(first)
    world.gate.heldReports.last shouldBe (1 -> 0.0)
    clock.advance(java.time.Duration.ofSeconds(90))
    first.drain()
    world.gate.heldReports.last shouldBe (1 -> 90.0)
    clock.advance(java.time.Duration.ofSeconds(30))
    world.families.unanswered = Set.empty
    first.drain()
    world.gate.promotions.last shouldBe (Seq(120.0) -> IdentityModelMetrics.Phase.Drain)
    world.gate.heldReports.last shouldBe (0 -> 0.0)
    // held again, then answered while the worker is down: promoted at boot
    world.families.unanswered = Set("Lalka")
    world.scrape(first, Multikino, Seq(movie(Multikino, "Lalka", Some(2026))))
    first.drain()
    clock.advance(java.time.Duration.ofSeconds(300))
    world.families.unanswered = Set.empty
    world.service().takeUp()
    thePoint {
      world.gate.promotions.last shouldBe (Seq(300.0) -> IdentityModelMetrics.Phase.Boot)
      world.gate.heldReports.last shouldBe (0 -> 0.0)
    }
  }

  it should "hide a listing new to the model until it is taken in, by default: shown, it took a film the site showed off it" in {
    IdentityModelService.NewWhilePending.Default shouldBe IdentityModelService.NewWhilePending.Hidden
  }

  it should "hold a listing its venue re-keyed as a changed one, its old version served meanwhile, across a restart too" in {
    // DE Mal seh'n Kino, 2026-11-06: a scrape that dropped the film's page turned its Native key Published; the gate took
    // it for new, and its film went off the site until it was taken in. Its old version is its stand-in now.
    def unpaged(cinema: Cinema, title: String, year: Int) = CinemaMovie(Movie(title, releaseYear = Some(year)), cinema, None, None, None, Nil, Nil,
      Seq(Showtime(LocalDateTime.of(2026, 10, 1, 18, 0), None)))
    Seq(false, true).foreach { restart =>
      val world   = new World
      val first   = world.service()
      first.takeUp()
      world.scrape(first, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
      first.drain()
      val paged = first.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).loneElement.key
      def film(service: IdentityModelService) = service.peek(10.seconds).get.resolution.decisions
        .filter(_.members.exists(_.venue == Multikino.displayName)).flatMap(_.film).distinct.loneElement
      val took = film(first)
      world.families.unanswered = Set("Lalka")
      world.scrape(first, Multikino, Seq(unpaged(Multikino, "Lalka", 2025)))        // re-keyed: no page now
      first.drain()
      val service = if (restart) { val again = world.service(); again.takeUp(); again } else first
      withClue(s"restart $restart") {
        service.peek(10.seconds).get.listings.filter(_.venue == Multikino.displayName).map(_.key) shouldBe Seq(paged)
        film(service) shouldBe took
        world.families.unanswered = Set.empty
        service.drain()
        // the old key is let go -- kept for its facts alone, as every listing that left while its title is billed is
        // (ListingRetention), never billed
        val now = service.peek(10.seconds).get.listings.filter(l => l.venue == Multikino.displayName && !l.isKept).loneElement.key
        now should not be paged
        film(service) shouldBe took
        world.pendingStore.read() shouldBe empty
      }
    }
  }

  it should "take a listing held past its bound in at once, whatever it still waits on, and count it -- at boot too" in {
    // the backstop: a question the queue does not reach never holds a listing longer than MaxHold
    Seq(false, true).foreach { atBoot =>
      val world = handDrained(new World)
      val clock = world.clock.asInstanceOf[_root_.tools.MutableClock]
      val first = world.takenUp()
      world.lalkaVersionHeld(first)
      clock.advance(ModelInputGate.MaxHold.plusSeconds(1))
      if (atBoot) world.service().takeUp() else first.drain()
      withClue(s"at boot $atBoot") {
        world.gate.bounds.lastOption.map(_.size) shouldBe Some(1)
        world.gate.heldReports.last shouldBe (0 -> 0.0)
        world.pendingStore.read() shouldBe empty
      }
    }
  }

  it should "wake a question a key's later announcement reached after the question read it, the two merged to the later" in {
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Matilda")))
    service.drain()
    val query = CandidateQuery.Title("Matilda")
    val key   = "q:" + query.sortKey
    service.observed(key)
    world.reads.reading(Question.Candidate(query))(key)                                // the question reads it anew, after the first
    service.observed(key)
    service.drain().map(_.familiesResolved) shouldBe Some(1)
  }

  it should "take a listing billed as the model holds it in at once, whatever its family has not answered" in {
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    world.families.unanswered = Set("Lalka")
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    thePoint {
      world.pendingStore.read() shouldBe empty
      world.families.asked shouldBe empty
    }
  }

  it should "name only the listings taken in past the bound in its warning, and tell its metrics of the ones taken in time" in {
    val world = handDrained(new World)
    val clock = world.clock.asInstanceOf[_root_.tools.MutableClock]
    val service = world.takenUp()
    world.families.unanswered = Set("Lalka", "Matilda")
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025))))
    clock.advance(java.time.Duration.ofMinutes(5))
    world.scrapeAndDrain(service, Helios, Seq(movie(Helios, "Matilda")))
    clock.advance(ModelInputGate.MaxHold.minusMinutes(5).plusSeconds(1))
    world.families.unanswered = Set("Lalka")                                           // Matilda's answered; Lalka's never will be
    val logged = tools.LogCapture.thisThread(classOf[ModelInputGate].getName) { service.drain() }
    thePoint {
      logged.map(_.getFormattedMessage) shouldBe Seq(
        s"identity model: 1 held listing(s) taken in past the 10 min bound: ${Multikino.displayName} | Lalka (601s)")
      world.gate.bounds.last shouldBe Seq(601.0)
      world.gate.promotions.last shouldBe (Seq(301.0) -> IdentityModelMetrics.Phase.Drain)
    }
  }

  it should "tell its metrics of no promotion when every listing it takes in came past the bound" in {
    val world = handDrained(new World)
    val clock = world.clock.asInstanceOf[_root_.tools.MutableClock]
    val service = world.takenUp()
    world.lalkaVersionHeld(service)
    clock.advance(ModelInputGate.MaxHold.plusSeconds(1))
    service.drain()
    thePoint {
      world.gate.bounds.last shouldBe Seq(601.0)
      world.gate.promotions shouldBe empty
    }
  }

  it should "show several listings new to it in key order" in {
    val world   = new World
    val service = world.takenUp()
    world.families.unanswered = Set("Lalka", "Matilda")
    world.scrape(service, Multikino, Seq(movie(Multikino, "Matilda"), movie(Multikino, "Lalka", Some(2025))))
    service.drain()
    service.peek(10.seconds).get.resolution.decisions.flatMap(_.members.map(_.rawTitle)) shouldBe Seq("Lalka", "Matilda")
  }

  it should "hold a re-keyed listing over the first, by key, of the versions its venue held under the same title" in {
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka"), movie(Multikino, "LALKA")))
    val first = listingsOf(Map(Multikino -> Seq(movie(Multikino, "Lalka"), movie(Multikino, "LALKA")))).map(_.key).minBy(ListingKey.serialised)
    world.families.unanswered = Set("lalka")
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "lalka")))
    world.pendingStore.read().loneElement.ready.map(_.key) shouldBe Some(first)
  }

  it should "let a held listing go once its questions are answered and its venue bills it again" in {
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.lalkaVersionHeld(service)
    world.families.unanswered = Set.empty
    world.scrapeAndDrain(service, Multikino, Seq(movie(Multikino, "Lalka", Some(1968))))
    thePoint {
      world.pendingStore.read() shouldBe empty
      world.gate.heldReports.last shouldBe (0 -> 0.0)
    }
  }

  it should "let a held listing go once its venue bills it no more" in {
    val world   = handDrained(new World)
    val service = world.takenUp()
    world.lalkaVersionHeld(service)
    world.scrapeAndDrain(service, Multikino, Nil)
    thePoint {
      world.pendingStore.read() shouldBe empty
      world.gate.heldReports.last shouldBe (0 -> 0.0)
    }
  }

  it should "give each listing the families of the model, once it has taken them up" in {
    val world   = new World
    val service = world.takenUp()
    world.scrape(service, Multikino, Seq(movie(Multikino, "Lalka", Some(2025)), movie(Multikino, "Matilda")))
    service.drain()
    val families = service.familyOf(10.seconds).get
    thePoint {
      families.keySet.map(_.rawTitle) shouldBe Set("Lalka", "Matilda")
      families.values.toSet.size shouldBe 2
    }
  }

  it should "answer none to a reader once its scheduler is shut down" in {
    val world     = new World
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    val service   = new IdentityModelService(() => world.newResolver(), world.reads, () => Nil, normalizer, 1.second, scheduler, clock = _root_.tools.SpecClock.Pinned)
    SpecPool.shuttingDown(scheduler) { () }
    service.peek(1.second) shouldBe None
  }
}
