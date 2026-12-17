package scripts

import models.{ImdbId, TmdbId}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind, TmdbStore, TmdbStoreWrites}
import clients.tools.ConstantHttpFetch
import org.bson.{BsonArray, BsonDocument, BsonInt64}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{ForwardingIdentityLookups, IdentityLookups, IdentityResolver, IdentityTraceSink, InMemoryIdentityModelStore, TakeFlips}
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, Hit, VoterFamily}

import tools.MutableClock

import java.nio.file.Path
import java.time.{Clock, Duration, Instant, ZoneOffset}
import tools.ThePoint.thePoint

/** The drift replay's queue asks what production's asker asks: a family question whose answer was filed and is fresh is
 *  not asked of the recording's sites again — read again, the recording's answer replaced the one filed, which the whole
 *  resolve reads (PL "LALKA / DOLLY", seed 2, run 3154). */
class IdentityDriftSpec extends AnyFlatSpec with Matchers with tools.ScratchDirectories {
  private val question = VoterFamily.RottenTomatoes -> "title|Lalka Dolly"
  private val id       = FamilyAnswerStore.questionId(question._1, question._2)

  /** prod's filed answer to `question`, held back by a gate that holds every question (seed 2's held it). */
  private def filed(clock: MutableClock) = {
    val inner = new InMemoryTmdbDocuments
    inner.put(TmdbKind.Family, Seq(id -> new BsonDocument("hits", new BsonArray()).append(TmdbStore.FetchedAt, BsonInt64(clock.millis()))))
    val docs = new IdentityDrift.GatedDocuments(inner, new IdentityDrift.Share(2, 100))
    docs -> new FamilyAnswerStore(docs, clock)
  }

  // Step 6's price (the owner, 2026-10-31): a Pending take is served as decided on the inputs as they stand; the replay
  // counts, by the kind of input it awaited, how often that provisional take differs from the whole resolve's final one.
  "the pending tally" should "count each provisional take under every kind it awaited, and those differing from the final" in {
    import models.ListingKey
    val rose: ListingKey = ListingKey.Published("QFT", "Rose (2023)", None, Nil)
    val ties: ListingKey = ListingKey.Published("Chichester", "The Ties That Bind Us", None, Nil)
    val reference = Map(rose -> IdentityDrift.Take("tmdb:901251", "OwnMatch", ""), ties -> IdentityDrift.Take("tmdb:1460982", "OwnMatch", ""))
    val tally = IdentityDrift.PendingTally.of(Seq(
      IdentityDrift.PendingServed(rose, "tmdb:1069112", Set("pool-record", "search")),
      IdentityDrift.PendingServed(rose, "tmdb:901251", Set("pool-record")),
      IdentityDrift.PendingServed(ties, "none", Set("page"))), reference)
    thePoint {
      tally.byKind shouldBe Map("pool-record" -> (2, 1), "search" -> (1, 1), "page" -> (1, 1))
      tally.all shouldBe (3, 2)
      (tally + tally).all shouldBe (6, 4)
      tally.lines.last should include("any")
    }
  }

  // The settle rule (the owner, 2026-10-31): a take settles only once every question it depends on is answered or given
  // up on. The replay gives a family question up as unreachable, as the worker's memory gives one up after its failures
  // in a row; one failed fewer times is in its backoff, and the take is Pending.
  "the replay's give-up" should "give a question up once answered, never failed or unreachable -- never in its backoff" in {
    thePoint {
      StageAnswers.givenUp(answered = false, failures = None) shouldBe true
      StageAnswers.givenUp(answered = true, failures = Some(1)) shouldBe true
      (1 until tools.AgreementQuestionRounds.Attempts).foreach(n => StageAnswers.givenUp(answered = false, failures = Some(n)) shouldBe false)
      StageAnswers.givenUp(answered = false, failures = Some(tools.AgreementQuestionRounds.Attempts)) shouldBe true
    }
  }

  // A catalogue question the recording cannot answer (a Wikidata id it never met: a gap, served as `{}`) is a FAILED ask,
  // as the worker's memory records one: attempted, so the cluster waiting on it settles, and given up as unreachable after
  // the replay's attempts, so the settle goes quiet. Unmarked, every DE family walk meeting webedia 186596 ran its settle's
  // 60 rounds on every subset (Identity family explorer #5).
  "the replay's catalogue asks" should "mark a failed ask attempted, in its backoff until given up as unreachable" in {
    import services.identity.vocabulary.{CatalogueId, CatalogueQuestion, Question}
    val de  = models.Country.all.find(_.code == "de").get
    val gap = new ConstantHttpFetch("{}")
    val sources = new StageAnswers.Sources {
      def country: models.Country                            = de
      def normalizer: services.titles.TitleNormalizer        = services.titles.TitleNormalizer.forCountry(de)
      def families: Seq[VoterFamily]                         = Nil
      def sources: Map[VoterFamily, services.agreementasks.FamilySource] = Map.empty
      def fetch: tools.HttpFetch                             = gap
      def posterImages(tmdbId: TmdbId): Seq[clients.TmdbClient.PosterImage] = Nil
      def find(imdb: ImdbId): services.identity.vocabulary.Answer[Option[TmdbId]] = services.identity.vocabulary.Answer.Unknown
    }
    val clock    = new MutableClock(Instant.parse("2026-11-07T08:00:00Z"))
    val answers  = new StageAnswers(sources, new InMemoryTmdbDocuments, clock, _ => None)
    val asked    = CatalogueQuestion.Id(CatalogueId("webedia", "186596"))
    val question = Question.Catalogue(asked)
    answers.attempted(question) shouldBe false
    answers.fileCatalogue(Seq(asked))
    answers.attempted(question) shouldBe true
    answers.tried(question) shouldBe true
    answers.givenUp(question) shouldBe false
    (2 to tools.AgreementQuestionRounds.Attempts).foreach(_ => answers.fileCatalogue(Seq(asked)))
    thePoint {
      answers.givenUp(question) shouldBe true
      answers.unreachableCatalogue shouldBe Set(asked)
    }
  }

  // ...and what it costs: how many listings each projection serves Pending, and for how long each stays so.
  "the pending spans" should "count the listings Pending at each projection and time each stretch, decided or still open" in {
    import models.ListingKey
    val (a, b) = (ListingKey.Published("QFT", "Rose (2023)", None, Nil), ListingKey.Published("Chichester", "Hamlet", None, Nil))
    val start  = Instant.parse("2026-10-31T12:00:00Z")
    val spans  = new IdentityDrift.PendingSpans
    spans.record(1, start, 2, Set(a, b))
    spans.record(2, start.plusSeconds(300), 2, Set(b))
    spans.record(3, start.plusSeconds(600), 2, Set(b))
    val summary = spans.summary
    thePoint {
      summary.counts shouldBe Seq((2, 2), (1, 2), (1, 2))
      summary.decided shouldBe Seq((1, 5L))                     // a: Pending one projection, 5 minutes
      summary.open shouldBe Seq((3, 10L))                       // b: Pending from the first to the last
      summary.listings shouldBe 2
      summary.line should (include("peak 2 of 2") and include("1 still Pending at the end"))
    }
  }

  /** A gate holding every question, drawn as `draw` draws (the worker's: the share's own keyed draw). */
  private def gateOf(draw: IdentityDrift.Share => IdentityDrift.FillDraw = identity): IdentityDrift.Gate = {
    val share = new IdentityDrift.Share(8, 100)
    new IdentityDrift.Gate(services.identity.NoFilmLookups, share, draw(share), new IdentityDrift.Scenario)
  }

  "a fill" should "file each held question by its own draw, whatever else was asked" in {
    def filedFilms(asked: Seq[TmdbId]): Set[TmdbId] = {
      val gate = gateOf()
      asked.foreach(film => gate.film(film) shouldBe Answer.Unknown)
      gate.release(0.5).films
    }
    val asked = (1 to 200).map(TmdbId(_))
    val alone = filedFilms(asked)
    thePoint {
      alone.size should (be > 50 and be < 150)
      // one question more, asked first: every other question's fate is the one it had without it
      filedFilms(TmdbId(0) +: asked) - TmdbId(0) shouldBe alone
      filedFilms(asked.reverse) shouldBe alone
    }
  }

  // THE SCENARIO GUARD (scripts/ci/drift_scenario.py, identity-drift-check.sh): head and base of the differential gate
  // must meet the same scenario on a seed. The harness before 3e97bde52 drew every fill from one stream, so a head asking
  // one question more re-dealt every later draw (DE seed 8's Geister, drift 42003442640) -- unseen for two weeks.
  "the scenario guard" should "see the same draws for the questions both sides ask under keyed fills, and other ones under a harness that couples them again" in {
    /** One fill over `asked` (each a held record): the draws the scenario kept, as `scenario-<cc>.tsv` holds them. */
    def drawsOf(asked: Seq[TmdbId], draw: IdentityDrift.Share => IdentityDrift.FillDraw): Map[String, Boolean] = {
      val gate = gateOf(draw)
      asked.foreach(gate.film)
      gate.release(0.5)
      gate.scenario.rows(8).map(_.split('\t')).filter(_(1) == "fill").map(r => r(2) -> (r(3) == "1")).toMap
    }
    /** The old harness: one `Random` every question's draw comes from, in the questions' order. */
    val sharedStream: IdentityDrift.Share => IdentityDrift.FillDraw = _ => {
      val rng = new scala.util.Random(8)
      (_: String, _: Int, fraction: Double) => rng.nextDouble() < fraction
    }
    /** What scripts/ci/drift_scenario.py compares: the draws both sides made, that differ (drift_scenario_test.py holds
     *  the comparison itself to a coupled harness's rows). */
    def differing(head: Map[String, Boolean], base: Map[String, Boolean]) = head.keySet.intersect(base.keySet).filter(k => head(k) != base(k))
    val asked = (1 to 200).map(TmdbId(_))
    // the head asks film 0 first: one question more than its base
    val (keyedHead, keyedBase) = (drawsOf(TmdbId(0) +: asked, identity), drawsOf(asked, identity))
    thePoint {
      keyedHead.keySet -- keyedBase.keySet shouldBe Set("1:f:0")
      differing(keyedHead, keyedBase) shouldBe empty
      differing(drawsOf(TmdbId(0) +: asked, sharedStream), drawsOf(asked, sharedStream)) should not be empty
      gateOf().scenario.digest should startWith("arrangement ")
    }
  }

  "asks" should "release a held answer rather than ask for it" in {
    val clock         = new MutableClock(Instant.parse("2026-10-20T13:26:32Z"))
    val (docs, store) = filed(clock)
    thePoint {
      StageAnswers.asks(store, Seq(question), id => docs.held(id) && { docs.release(id); true }) shouldBe empty
      store.wanted(id) shouldBe false
    }
  }

  it should "not ask again a gap a wait still lists once its answer was filed, the gate opened first (seed 2's order)" in {
    val clock         = new MutableClock(Instant.parse("2026-10-20T13:26:32Z"))
    val (docs, store) = filed(clock)
    // the cluster met the question while its answer was held: a gap its wait lists
    store.wanted(id) shouldBe true
    // every answer filed, then the wait's gaps handed to the queue again
    docs.openAll(store.noteFiled)
    thePoint {
      StageAnswers.asks(store, Seq(question), _ => false) shouldBe empty
    }
  }

  it should "ask a question not filed, and one filed longer ago than its kind keeps it" in {
    val clock         = new MutableClock(Instant.parse("2026-10-20T13:26:32Z"))
    val (docs, store) = filed(clock)
    docs.openAll(store.noteFiled)
    val unfiled = VoterFamily.RottenTomatoes -> "title|Halloween '26: Lalka ( Dolly)"
    StageAnswers.asks(store, Seq(question, unfiled), _ => false) shouldBe Seq(unfiled)
    clock.advance(Duration.ofDays(91))
    thePoint {
      StageAnswers.asks(store, Seq(question, unfiled), _ => false) shouldBe Seq(question, unfiled)
    }
  }

  "the replay's fill" should "announce its TMDB filings as the worker's TMDB store does: the stage's version moves for a search it read or a record it waits on" in {
    import services.identity.vocabulary.{Dependency, ObservationReads, Question}
    val swanLake = CandidateQuery.Title("Swan Lake")
    val store    = new FamilyAnswerStore(new InMemoryTmdbDocuments, new MutableClock(Instant.parse("2026-10-30T12:00:00Z")))
    val keys     = IdentityDrift.filingKeys(AnswersChanged(Set(swanLake), Set(TmdbId(1702782))), "en")
    keys.size shouldBe 2
    all(keys.map(TmdbStore.isKey)) shouldBe true
    // nothing read nor waited on: a take-up's thousands of filings move no version
    val before = store.version
    keys.foreach(store.noteFiled)
    store.version shouldBe before
    // UK Swan Lake, seed 3: the stage read Halstead's searches blind, and kept that read while its version stood -- the
    // fill filed them unannounced, and the broadcast take waited for a deploy's fresh stage. The search read through the
    // replay's index is filed by its own id; the record waited on by its own
    val index = new services.identity.agreement.SearchFilings(new ObservationReads, _ => (), store.fileSearch)
    IdentityDrift.searchReads(swanLakeLookups(), index.reads, "en").candidates(swanLake)
    store.follow(FamilyAnswerStore.Followed(_ == Question.Record(TmdbId(1702782)), _ == Dependency.searchId(swanLake), index.searchesReading))
    keys.foreach(store.noteFiled)
    // the hit's film names its record and, a document below the search, the search again
    thePoint {
      store.version shouldBe before + 3
      store.changedSince(before) shouldBe Some(Set(Dependency.searchId(swanLake), Question.Record(TmdbId(1702782)).id.get))
    }
  }

  // the capture-replay case of the drift-harness rule (docs/design/identity-no-drift.md): the replay's index of what its
  // searches read routes each filing of its fill to the searches the worker's own index routes it to -- the search's root
  // document and a hit's film, through the TMDB store's documents and its stored lookups (AgreementWiring)
  it should "file each search by its own id exactly as the worker's stored lookups and index file it, its root and its hit's film" in {
    import services.identity.vocabulary.{Dependency, ObservationReads}
    val (swanLake, giselle) = (CandidateQuery.Title("Swan Lake"), CandidateQuery.Title("Giselle"))
    val read = Set(Dependency.searchId(swanLake), Dependency.searchId(giselle))
    val clock = new MutableClock(Instant.parse("2026-10-30T12:00:00Z"))
    def wired(store: FamilyAnswerStore, lookups: ObservationReads => IdentityLookups): Unit = {
      val index = new services.identity.agreement.SearchFilings(new ObservationReads, _ => (), store.fileSearch)
      val asked = lookups(index.reads)
      Seq(swanLake, giselle).foreach(asked.candidates)
      store.follow(FamilyAnswerStore.Followed(_ => false, read, index.searchesReading))
    }
    // the worker: its TMDB store's documents, each search asked through its stored lookups into the stage's index
    val docs   = new InMemoryTmdbDocuments
    val feed   = new services.tmdb.FiledAnswerFeed
    val tmdb   = new TmdbStore(docs, clock, feed)
    val worker = new FamilyAnswerStore(docs, clock, feed)
    TmdbStoreWrites.search(tmdb, TmdbStore.titleSearchId("en", "Swan Lake"), Seq(Hit(TmdbId(1702782), "Swan Lake", None, Some(2025), 1.0)))
    TmdbStoreWrites.search(tmdb, TmdbStore.titleSearchId("en", "Giselle"), Seq(Hit(TmdbId(1702790), "Giselle", None, Some(2025), 1.0)))
    Seq(1702782, 1702790).foreach(TmdbStoreWrites.film(tmdb, _, 2025))
    wired(worker, reads => new services.lookupfill.StoredTmdbLookups(tmdb, "en", services.identity.UnansweredTmdbLookups, reads))
    // the replay: the recording's answers, each search asked through the harness's own reads
    val replay = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock)
    wired(replay, reads => IdentityDrift.searchReads(swanLakeLookups(), reads, "en"))
    def filed(store: FamilyAnswerStore)(file: => Unit): Option[Set[String]] = { val at = store.version; file; store.changedSince(at) }
    // its root filed again (a film more found), then the hit's film moved
    filed(worker)(TmdbStoreWrites.search(tmdb, TmdbStore.titleSearchId("en", "Swan Lake"),
      Seq(Hit(TmdbId(1702782), "Swan Lake", None, Some(2025), 1.0), Hit(TmdbId(1702783), "Swan Lake", None, Some(2026), 1.0)))) shouldBe
      filed(replay)(IdentityDrift.filingKeys(AnswersChanged(Set(swanLake), Set.empty), "en").foreach(replay.noteFiled))
    thePoint {
      filed(worker)(TmdbStoreWrites.film(tmdb, 1702790, 2026)) shouldBe
        filed(replay)(IdentityDrift.filingKeys(AnswersChanged(Set.empty, Set(TmdbId(1702790))), "en").foreach(replay.noteFiled))
      filed(replay)(IdentityDrift.filingKeys(AnswersChanged(Set.empty, Set(TmdbId(1702790))), "en").foreach(replay.noteFiled)) shouldBe
        Some(Set(Dependency.searchId(giselle)))
    }
  }

  /** The recording's TMDB answers for "Swan Lake" and "Giselle": one hit each. */
  private def swanLakeLookups(): IdentityLookups = new ForwardingIdentityLookups(services.identity.UnansweredTmdbLookups) {
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = query match {
      case CandidateQuery.Title("Swan Lake") => Answer.Known(Seq(Hit(TmdbId(1702782), "Swan Lake", None, Some(2025), 1.0)))
      case CandidateQuery.Title("Giselle")   => Answer.Known(Seq(Hit(TmdbId(1702790), "Giselle", None, Some(2025), 1.0)))
      case _                                 => Answer.Unknown
    }
  }

  "a listing's inputs" should "move with its model cluster's members, and at a step that moved listings with the model's take of it" in {
    val lalka = IdentityDrift.ModelCluster(members = 17, film = "tmdb:1321666")
    thePoint {
      IdentityDrift.inputsMoved(Some(lalka), Some(lalka.copy(members = 18)), listingsMoved = false) shouldBe true
      // PL Kino Eva's "LALKA", run 3509: new venues' listings came, its cluster kept its members, the model took it as none
      IdentityDrift.inputsMoved(Some(lalka), Some(lalka.copy(film = "none")), listingsMoved = true) shouldBe true
      // a deploy under the same rules moved nothing: the model's take moving there is a flip of the model's own
      IdentityDrift.inputsMoved(Some(lalka), Some(lalka.copy(film = "none")), listingsMoved = false) shouldBe false
      IdentityDrift.inputsMoved(Some(lalka), Some(lalka), listingsMoved = true) shouldBe false
      IdentityDrift.inputsMoved(None, Some(lalka), listingsMoved = false) shouldBe true
      // a listing no model cluster held at either step: nothing to tell its inputs apart by, read as moved as the members'
      // hash alone read it — the model take's clause only ever removes a flag
      IdentityDrift.inputsMoved(None, None, listingsMoved = false) shouldBe true
    }
  }

  // A flip the leg finds is fixed, never listed (the owner, 2026-10-27). The one exception is a check's birth (the ratchet,
  // scripts/ci/commit_rules.py; convergence-failures-2026-10-29 recommendation 2): what a new or tightened check
  // finds at birth is listed TEMPORARY, with an owner and when it goes, so the check lands green -- and the list only shrinks.
  it should "move with what its stage verdict read: an answer filed at a scrape moves it, the same receipt does not" in {
    import services.identity.vocabulary.{Dependency, Question}
    import services.identity.vocabulary.VoterFamily
    val asked    = Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Titans"))
    val unread   = services.identity.agreement.StoredVerdict("c1", 42L, Map(asked -> Dependency.Unanswered), None)
    val filed    = unread.copy(reads = Map(asked -> 7L))
    val receipt  = IdentityDrift.receiptOf(unread)
    thePoint {
      IdentityDrift.receiptMoved(Some(receipt), Some(IdentityDrift.receiptOf(filed))) shouldBe true      // DE "Titans", drift 4281
      IdentityDrift.receiptMoved(Some(receipt), Some(IdentityDrift.receiptOf(unread.copy()))) shouldBe false
      IdentityDrift.receiptMoved(Some(receipt), Some(IdentityDrift.receiptOf(unread.copy(listings = 43L)))) shouldBe true
      IdentityDrift.receiptMoved(None, Some(receipt)) shouldBe true
      IdentityDrift.receiptMoved(None, None) shouldBe false
    }
  }

  "the reviewed flips" should "hold nothing but a check's TEMPORARY birth rows, each with an owner and when it goes" in {
    val path = "test/resources/fixtures/identity-flips-allow.tsv"
    deploy.RepoFile.exists(path) shouldBe true
    val temporary = """(?i)^TEMPORARY\b.*\bowner:\s*\S+.*\bremove when\b\s*\S+.*""".r
    thePoint {
      IdentityDrift.flipAllowList(java.nio.file.Path.of(path)).filterNot(row => temporary.matches(row.reason.trim)) shouldBe empty
    }
  }

  // THE KNOWN-FLIPS BASELINE (the owner, 2026-10-29: "fail build only on new flips, focus in eliminating all old flips and
  // then fail on all flips"): a baselined listing's flip passes, counted; any other fails; a row whose seed ran without
  // its listing flipping is fixed; an empty baseline fails every flip, the strict gate.
  private def flip(venue: String, title: String) = {
    def taken(step: String, film: String) = TakeFlips.Taken(step, TakeFlips.Served(film, "OwnMatch"), moved = true)
    TakeFlips.Flip(models.ListingKey.Published(venue, title, None, Nil),
      Vector(taken("1 boot", "tmdb:1"), taken("6 gone", "tmdb:2"), taken("10 scrape", "tmdb:1")))
  }
  private def known(venue: String, title: String, seed: Int) =
    IdentityDrift.BaselineFlip("de", seed, venue, title, "tmdb:1 -> tmdb:2 -> tmdb:1", "2026-10-29", "red fixer of convergence #2527", "")

  "the known-flips baseline" should "pass a baselined flip as known and fail a new one" in {
    val flips   = Seq(1 -> flip("Werkstattkino e.V.", "CAMOUFLAGE"), 2 -> flip("CinemaxX Dammtor", "Titans"))
    val verdict = IdentityDrift.flipVerdict("de", flips, Seq(known("Werkstattkino e.V.", "CAMOUFLAGE", 2)), Seq(1, 2))
    thePoint {
      verdict.known.map(_._2.key.rawTitle) shouldBe Seq("CAMOUFLAGE")
      verdict.fresh.map(_._2.key.rawTitle) shouldBe Seq("Titans")
      verdict.fixed shouldBe empty
    }
  }

  it should "name a row fixed when its seed ran and its listing flipped in none, and judge no seed the run did not replay" in {
    val baseline = Seq(known("Werkstattkino e.V.", "CAMOUFLAGE", 1), known("CinemaxX Dammtor", "Titans", 2))
    thePoint {
      IdentityDrift.flipVerdict("de", Nil, baseline, Seq(1)).fixed.map(_.rawTitle) shouldBe Seq("CAMOUFLAGE")
      IdentityDrift.flipVerdict("de", Nil, baseline, Seq(1, 2)).fixed.map(_.rawTitle) shouldBe Seq("CAMOUFLAGE", "Titans")
    }
  }

  it should "cover only its own country, and fail every flip once empty: the strict gate" in {
    val flips = Seq(1 -> flip("Werkstattkino e.V.", "CAMOUFLAGE"))
    thePoint {
      IdentityDrift.flipVerdict("pl", flips, Seq(known("Werkstattkino e.V.", "CAMOUFLAGE", 1)), Seq(1)).fresh should have size 1
      IdentityDrift.flipVerdict("de", flips, Nil, Seq(1)).fresh should have size 1
    }
  }

  it should "read the checked-in baseline, every row with its seed, first sighting and owner" in {
    val path = java.nio.file.Path.of("test/resources/fixtures/identity-flip-backlog.tsv")
    thePoint {
      deploy.RepoFile.exists(path.toString) shouldBe true
      noException should be thrownBy IdentityDrift.flipBaseline(path)
    }
  }

  // THE STRUCK FLIPS (the owner, 2026-11-09, DE "Titans": a phantom feed's rival): a listing struck as an input artefact
  // covers its flips in its own country, and every row names the owner's decision
  "the struck flips" should "cover a struck listing's flips in its country alone, read off the checked-in list" in {
    val struck = IdentityDrift.struck(IdentityDrift.StruckFile)
    thePoint {
      struck.map(s => s.venue -> s.rawTitle) should contain(("Filmwelt Grünstadt", "Titans"))
      struck.exists(_.covers("de", flip("CinemaxX Dammtor", "Titans"))) shouldBe true
      struck.exists(_.covers("pl", flip("CinemaxX Dammtor", "Titans"))) shouldBe false
      struck.exists(_.covers("de", flip("Werkstattkino e.V.", "CAMOUFLAGE"))) shouldBe false
    }
  }

  they should "refuse a row without the owner's decision" in {
    val file = tools.TempDirectories.create("struck").resolve("identity-flips-struck.tsv")
    java.nio.file.Files.writeString(file, "# struck\ncountry\tvenue\trawTitle\tdecision\nde\tKino\tX\tlooks like an artefact\n")
    an[RuntimeException] should be thrownBy IdentityDrift.struck(file)
    java.nio.file.Files.writeString(file, "country\tvenue\trawTitle\tdecision\nde\tKino\tX\tOWNER-APPROVED 2026-11-09: a phantom\n")
    thePoint {
      IdentityDrift.struck(file) shouldBe Seq(IdentityDrift.Struck("de", "Kino", "X", "OWNER-APPROVED 2026-11-09: a phantom"))
    }
  }

  // THE KNOWN WRONG TAKES (the owner, 2026-12-07, DE "Spione unter uns"): a `wrong` row covers its listing's R1 wrong takes
  // in its own slice only, and every row names the owner's decision
  "the known wrong takes" should "cover a listing's wrong takes in its own slice alone, each row the owner's decision" in {
    val file = tools.TempDirectories.create("wrong").resolve("identity-flip-backlog.tsv")
    val header = IdentityDrift.BacklogHeader.mkString("\t")
    def row(note: String) = s"wrong\tde\t9\tdrift-slices/de/a\tLichtburg Dinslaken\tSpies among us\ttmdb:1 -> none\t2026-12-07\tidentity\t$note"
    java.nio.file.Files.writeString(file, s"$header\n${row("a pre-existing miss")}\n")
    an[RuntimeException] should be thrownBy IdentityDrift.knownWrong(file)
    java.nio.file.Files.writeString(file, s"$header\n${row("OWNER-APPROVED 2026-12-07: the full data misses")}\n")
    val known = IdentityDrift.knownWrong(file)
    known.map(k => (k.slice, k.venue, k.rawTitle)) shouldBe Seq(("drift-slices/de/a", "Lichtburg Dinslaken", "Spies among us"))
    def wrong(venue: String, title: String) = TakeFlips.Wrong(models.ListingKey.Published(venue, title, None, Nil), None,
      TakeFlips.Taken("1 boot", TakeFlips.Served("tmdb:1", "OwnMatch"), moved = true), "none")
    thePoint {
      known.head.covers("de", "drift-slices/de/a", wrong("Lichtburg Dinslaken", "Spies among us")) shouldBe true
      known.head.covers("de", "drift-slices/de/b", wrong("Lichtburg Dinslaken", "Spies among us")) shouldBe false
      known.head.covers("pl", "drift-slices/de/a", wrong("Lichtburg Dinslaken", "Spies among us")) shouldBe false
      known.head.covers("de", "drift-slices/de/a", wrong("Cine Circus", "Spione unter uns")) shouldBe false
      // a slice path the filesystem hands back decomposed is the same slice
      IdentityDrift.KnownWrong.sameSlice("drift-slices/de/prager-fr\u00fchling", "drift-slices/de/prager-fru\u0308hling") shouldBe true
    }
  }

  /** `inner`'s answers but those `held` names (`q:<sortKey>`, `f:<film>`, as [[IdentityDrift.Gate]] names them): what the
   *  fill has not filed yet. */
  private final class Withheld(inner: IdentityLookups) extends services.identity.InterceptedLookups(inner) {
    var held = Set.empty[String]
    protected def around[A](read: services.identity.LookupRead[A], ask: => Answer[A]): Answer[A] =
      if (services.identity.WithheldLookups.questionOf(read).exists(question => held(IdentityDrift.Gate.idOf(question)))) Answer.Unknown else ask
  }

  /** One slice through the incremental model, its answers filed as `held` shrinks: at each step the model must be the
   *  whole resolve of the listings seen and the answers filed, and its takes are recorded as the drift replay's are. */
  private final class SliceReplay(dir: String) {
    private val replayed  = services.identity.ReplayedSlice(Path.of(dir))
    private val slice     = replayed.slice
    private val reads     = replayed.reads
    private val inputs    = IdentityDrift.inputsOf(reads)
    val lookups           = new Withheld(reads.lookups)
    val listings          = slice.core ++ slice.context
    val model             = inputs.incremental(lookups, reads.normalizer, new InMemoryIdentityModelStore, "rules", IdentityTraceSink.Discard)
    val flips             = new TakeFlips
    private var seen      = Seq.empty[services.identity.measures.Listing]
    private def takesOf(decisions: Seq[services.identity.measures.ResolverDecision]) =
      decisions.flatMap(d => d.members.map(_ -> IdentitySlice.filmOf(d))).toMap
    def takes(title: String): Map[String, String] =
      takesOf(model.decisions).collect { case (key, film) if key.rawTitle == title => key.venue -> film }
    def scraped(step: String, venues: String => Boolean): Unit = {
      val arriving = listings.filter(listing => venues(listing.venue))
      seen ++= arriving
      model.batch(seen = arriving)
      check(step)
    }
    /** `venues`' listings leave as the worker's drain has them leave ([[services.identity.ListingRetention]]): kept, marked
     *  so, while a present listing bills their title, else gone. */
    def left(step: String, venues: String => Boolean): Unit = {
      val (leaving, staying) = seen.partition(listing => venues(listing.venue))
      val kept    = services.identity.ListingRetention.retained(leaving, staying, reads.normalizer)
      seen = staying ++ kept
      model.batch(seen = kept, gone = leaving.map(_.key).filterNot(kept.map(_.key).toSet))
      check(step)
    }
    def held: Seq[services.identity.measures.Listing] = model.listings
    def filed(step: String, queries: Set[CandidateQuery], films: Set[TmdbId]): Unit = {
      lookups.held = lookups.held -- queries.map(query => s"q:${query.sortKey}") -- films.map(film => s"f:$film")
      model.batch(answered = AnswersChanged(queries, films))
      check(step)
    }
    private def check(step: String): Unit = {
      val now     = takesOf(model.decisions)
      val pending = IdentityDrift.pendingOf(model.decisions)
      now shouldBe takesOf(IdentityResolver.resolve(seen, lookups, reads.normalizer, inputs).decisions)
      flips.record(step, now.map { case (key, film) => key -> TakeFlips.Served(film, "", pending(key)) }, _ => true)
    }
  }

  // STEP 6 (the owner, 2026-10-31; it replaces 2026-10-29's agree-or-none): while a film's record is pending, the take is
  // the decision on the inputs as they stand -- the film weighed on its hits, its record's facts unknown -- served
  // provisionally (Pending, the record named), never a previous take nor none in its place. A provisional take is no take
  // to the flip check. Each case was a convergence flip, replayed as its seed filed it.

  "a search filed before the records of the films it names" should "move no take back and forth" in {
    // Convergence #2527 (run 3757), takes-drift-1 (united-kingdom): seed 1's gate held flicks.co.uk's "Rose (2023)" search
    // and the records of the films it names. The fill filed the search at step 2 and "Rose Parade 2023"'s record at step 8;
    // between them the listing took the parade, which only its record (a 90-minute US broadcast) denies, then went back to
    // Oplev's "Rose" (2022).
    val replay = new SliceReplay("test/resources/fixtures/identity-slices/uk-queen-s-film-theatre-belfast-rose-2023--4f64ad1a")
    val search = CandidateQuery.Title("Rose (2023)")
    replay.lookups.held = Set(s"q:${search.sortKey}", "f:1069112")
    replay.scraped("boot", _ => true)
    replay.filed("the search filed", Set(search), Set.empty)
    // the parade's hit decides as it stands, provisionally: Pending on its record
    replay.takes("Rose (2023)").values.toSet shouldBe Set("tmdb:1069112")
    IdentityDrift.pendingOf(replay.model.decisions).map(_.rawTitle) should contain ("Rose (2023)")
    replay.filed("its record filed", Set.empty, Set(TmdbId(1069112)))
    thePoint {
      replay.flips.flips.map(_.line) shouldBe empty
      replay.takes("Rose (2023)").values.toSet shouldBe Set("tmdb:901251")
    }
  }

  "a bare title whose rival's record is pending" should "take what its inputs as they stand take, the rival weighed on its hits" in {
    // Drift 3810, takes-drift-1 (germany), with the rival's record left out of the pool: Metropol-Kino-Center's bare "Madoka
    // Magica - Der Film: Rebellion" took the 2013 film (212162) at boot, the 1962 "Rebellion" (42997) once its record was
    // filed, and 212162 again once Filmhaus (Langerringen)'s listing joined it.
    val replay = new SliceReplay("test/resources/fixtures/drift-slices/de/metropol-madoka-6a9b3bcc")
    replay.lookups.held = Set("f:42997")
    replay.scraped("boot", _ == "Metropol-Kino-Center")
    // alone, the pooled vote ties the two films exactly (the next case): neither is taken, the rival's record pending or not
    replay.takes("Madoka Magica - Der Film: Rebellion") shouldBe Map("Metropol-Kino-Center" -> "none")
    replay.filed("the rival's record filed", Set.empty, Set(TmdbId(42997)))
    replay.scraped("Filmhaus's listing", _ => true)
    thePoint {
      replay.flips.flips.map(_.line) shouldBe empty
      replay.takes("Madoka Magica - Der Film: Rebellion").values.toSet shouldBe Set("tmdb:212162")
    }
  }

  "a namesake whose record is pending" should "not move the take its billing's own text credits, before or after it is filed" in {
    // Drift 3810, takes-drift-2 (united-kingdom), with the namesake's record left out of the pool: Chichester's "The Ties
    // That Bind Us" took the 2025 film (1096642) at boot, the model's take 1460982 once its record was filed at step 8, and
    // 1096642 again when the agreement corrected it at settle. Its synopsis ends "writer/director Carine Tardieu", whom
    // Wikidata credits with 1096642 (L'Attachement): the director measure takes it ([[CreditMeasures.creditedByText]]),
    // weighed on the namesake's hits while its record is pending and on its record once filed -- no flip.
    val replay = new SliceReplay("test/resources/fixtures/drift-slices/uk/chichester-ties-1231860f")
    replay.lookups.held = Set("f:1460982")
    replay.scraped("boot", _ => true)
    replay.takes("The Ties That Bind Us").values.toSet shouldBe Set("tmdb:1096642")
    replay.filed("its record filed", Set.empty, Set(TmdbId(1460982)))
    thePoint {
      replay.flips.flips.map(_.line) shouldBe empty
      replay.takes("The Ties That Bind Us").values.toSet shouldBe Set("tmdb:1096642")
    }
  }

  "a bare title its pooled scoring ties between two films" should "take neither while they tie, and its film once a fact separates them" in {
    // The drift slice of DE Metropol-Kino-Center's bare "Madoka Magica - Der Film: Rebellion" (11 of 12 seeds): alone it
    // measured 1962's "Rebellion" (42997) and 2013's Madoka film (212162) `segment` alike, 46.3% each, and the pooled vote
    // took 42997 by its lower id -- 212162 -> 42997 -> 212162 as Filmhaus (Langerringen)'s dated listing left and came
    // back. A tie the pool makes is no evidence for either film: unmatched, until Filmhaus's dated listing separates them
    // (gone outright, not kept, Metropol is alone again and unmatched again, as a whole resolve of it alone is).
    val replay = new SliceReplay("test/resources/fixtures/drift-slices/de/metropol-madoka-6a9b3bcc")
    val title  = "Madoka Magica - Der Film: Rebellion"
    replay.scraped("boot", _ == "Metropol-Kino-Center")
    replay.takes(title) shouldBe Map("Metropol-Kino-Center" -> "none")
    replay.scraped("Filmhaus's listing", _ => true)
    replay.takes(title).values.toSet shouldBe Set("tmdb:212162")
    // leaving as the worker's drain has it leave, its facts kept, it still separates them (the next case)
    replay.left("Filmhaus's listing leaves", _ == "Filmhaus (Langerringen)")
    thePoint {
      replay.takes(title)("Metropol-Kino-Center") shouldBe "tmdb:212162"
      replay.flips.flips.map(_.line) shouldBe empty
    }
  }

  // The owner's lifetime of identity facts, beside the kept-apart rule (identity design, 2026-11-01, "B"): a kept listing
  // joins no present listing whose feed link the present sources overrule -- and still keeps a bare present listing on
  // its film where nothing overrules it. DE Metropol's bare "Madoka Magica - Der Film: Rebellion" stays on the 2013 film
  // while Filmhaus (Langerringen)'s dated listing is away, its facts kept.
  "a bare title beside a kept dated listing of its film" should "stay on that film while the dated listing is kept" in {
    val replay = new SliceReplay("test/resources/fixtures/drift-slices/de/metropol-madoka-6a9b3bcc")
    val title  = "Madoka Magica - Der Film: Rebellion"
    replay.scraped("boot", _ => true)
    replay.left("Filmhaus's listing leaves", _ == "Filmhaus (Langerringen)")
    thePoint {
      replay.held.filter(_.venue == "Filmhaus (Langerringen)").map(_.kept).distinct shouldBe Seq(true)   // kept, marked
      replay.takes(title)("Metropol-Kino-Center") shouldBe "tmdb:212162"
      replay.flips.flips.map(_.line) shouldBe empty
    }
  }

  "a cluster whose fallback's record is pending" should "be Pending, saying what it waits on, and take its fallback once filed" in {
    // Drift 3991 (the precise none, a229501a7): US "Parkway Drive: Home" x123 went none -> tt47657111 -> none -> tt47657111.
    // Every TMDB candidate is denied it; it falls back to IMDb's tt47657111, whose record (fallback id -181874839) the
    // seeds' gate held. Held, its decision told nothing pending (Vetoed, no lookup unanswerable), so the flip check read a
    // take given up. It now names the records its pools await; what it serves meanwhile is the decision on the fallback
    // as its hits carry it (step 6).
    val replay = new SliceReplay("test/resources/fixtures/drift-slices/us/parkway-drive-home-2abd6734")
    val title  = "Parkway Drive: Home"
    replay.lookups.held = Set("f:-181874839")
    replay.scraped("boot", _ => true)
    IdentityDrift.pendingOf(replay.model.decisions).map(_.rawTitle) should contain (title)
    replay.filed("the fallback's record filed", Set.empty, Set(TmdbId(-181874839)))
    thePoint {
      replay.flips.flips.map(_.line) shouldBe empty
      replay.takes(title).values.toSet shouldBe Set("imdb:tt47657111")
    }
  }

  // A SLICE IS GREEN EXACTLY WHEN ITS LISTINGS' REPLAY OVER THE RECORDING IS (the owner, 2026-10-31): the UK "Alice" and
  // "Swan Lake" slices, cut short of what their replay asks (54 requests), replayed red at Halstead and Woodbridge where
  // the country's replay was clean -- a red of the cut's. The cut is now CLOSED (IdentityDrift.cut) or it fails.

  /** `source`'s slice cut SHORT into a scratch directory: half its HTTP answers and every filed answer gone. */
  private def cutShort(source: String): (Path, IdentitySlice.Slice) = {
    val original = IdentitySlice.readSlice(Path.of(source))
    val dir      = tempDirectory("drift-slice-cut")
    val http     = original.http.toSeq.sortBy(_._1.render).zipWithIndex.collect { case (note, i) if i % 2 == 0 => note }.toMap
    IdentitySlice.writeSlice(dir, original.copy(http = http, filed = tools.FiledAnswers.of(original.country).copy(source = original.filed.source)))
    dir -> original
  }

  /** The whole of `original` as the recording a cut widens from: its HTTP answers and its filed ones. */
  private def recordingOf(original: IdentitySlice.Slice): IdentityDrift.SliceRun.Widen = {
    val recording = new tools.SliceHttp.Replaying(original.http)
    IdentityDrift.SliceRun.Widen(recording, recording.gapsMet.contains, original.filed)
  }

  "a drift slice's cut" should "close: what the slice lacks read from the recording until, alone, it lacks nothing and finds what the recording finds" in {
    val (dir, original) = cutShort("test/resources/fixtures/drift-slices/de/werkstattkino-camouflage-07fb3fab")
    val short = new IdentityDrift.SliceRun(dir)
    short.run(Seq(1), IdentityDrift.Options().gate)
    short.lacking should not be empty
    val cut = IdentityDrift.cut(dir, Seq(1, 2), IdentityDrift.Options().gate, recordingOf(original))
    thePoint {
      withClue(cut.differences.mkString("\n"))(cut.closed shouldBe true)
      cut.lacking shouldBe empty
      // what the slice keeps is what its replay reads: the filed family answers came back with the HTTP ones
      IdentitySlice.readSlice(dir).filed.families.keySet should not be empty
      IdentitySlice.readSlice(dir).filed.families.keySet.subsetOf(original.filed.families.keySet) shouldBe true
    }
  }

  it should "not be closed while the slice alone lacks a request, or finds a divergence or flip the recording's replay does not" in {
    val none  = IdentityDrift.Findings(Nil, Nil)
    val take  = IdentityDrift.Take("tmdb:1702782", "Broadcast", "")
    val key   = models.ListingKey.parse("N\u0000Empire Theatre Halstead\u0000https://empire-theatre.co.uk/f=545975\u0000Swan Lake").get
    val red   = IdentityDrift.Findings(Seq(IdentityDrift.Divergence("uk", 3, "settled", key, take, IdentityDrift.Take("none", "absent", ""))), Nil)
    IdentityDrift.Cut(1, none, none, Nil).closed shouldBe true
    IdentityDrift.Cut(1, none, none, Seq("GET https://v3.sg.media-imdb.com/suggestion/m/Manon.json")).closed shouldBe false
    val cutRed = IdentityDrift.Cut(1, none, red, Nil)
    thePoint {
      cutRed.closed shouldBe false
      cutRed.differences shouldBe Seq("only in the slice: divergence Empire Theatre Halstead | Swan Lake: whole tmdb:1702782, incremental none [settled, seed 3]")
      // the same red on both sides is the listings' own, which the slice holds: closed
      IdentityDrift.Cut(1, red, red, Nil).closed shouldBe true
    }
  }

  "a drift replay's filed IMDb find" should "be read noted, so the slice cut by it keeps it" in {
    val country = models.Country.all.find(_.code == "uk").get
    val filed   = tools.FiledAnswers.of(country)
    val withFind = filed.copy(capture = filed.capture.copy(finds = Map(ImdbId("tt0048561") -> Some(TmdbId(18148)))))
    val replaying = new tools.SliceHttp.Replaying(Map.empty)
    val reads   = new IdentitySlice.Reads(country, replaying, replaying.gaps, Clock.fixed(Instant.parse("2026-10-20T13:36:30Z"), ZoneOffset.UTC),
      withFind, tools.ProdState.none)
    val clock   = new MutableClock(Instant.parse("2026-10-20T13:36:30Z"))
    val answers = new IdentityDrift.Answers(reads, new InMemoryTmdbDocuments, clock, _ => None)
    thePoint {
      answers.tmdbOf(ImdbId("tt0048561")) shouldBe Answer.Known(Some(18148))
      reads.findsRead.get(ImdbId("tt0048561")) shouldBe Some(18148)
    }
  }

  /** DE "Geister" at Bali-Kino (drift seed 8): the slice's run on a clock at its recording, its core listings (the arriving ones) and the rest (the booted). */
  private final case class Geister(run: IdentityDrift.SliceRun, clock: MutableClock, core: Set[models.ListingKey],
                                   arriving: Seq[services.identity.measures.Listing], booted: Seq[services.identity.measures.Listing])
  private def geisterSlice(): Geister = {
    val run   = new IdentityDrift.SliceRun(Path.of("test/resources/fixtures/drift-slices/de/bali-kino-geister-2e6e9eaa"))
    val clock = new MutableClock(run.slice.recordedAt)
    val core  = run.slice.core.map(_.key).toSet
    val (arriving, booted) = run.listings.partition(l => core(l.key))
    Geister(run, clock, core, arriving, booted)
  }

  /** A replay worker behind the full gate, booted on `booted` and projected, then handed `arriving` in one scrape. */
  private def gatedWorkerWithArrivalsHeld(run: IdentityDrift.SliceRun, clock: MutableClock, booted: Seq[services.identity.measures.Listing],
                                          arriving: Seq[services.identity.measures.Listing]): IdentityDrift.Worker = {
    val gated = new IdentityDrift.Worker(run.readsAt(clock), seed = 8, gatePercent = 100, clock,
      gating = families => services.identity.ListingReadiness.all(families))
    gated.boot(booted); gated.project()
    gated.scraped(arriving)
    gated
  }

  // Fix 1's input gate, as the drift replay models it (docs/design/identity-structural-fixes.md, fix 3): the replay's worker
  // holds a listing through the worker's own gate (ModelInputGate), its readiness the live stage's questions of the listing
  // against the replay's answers -- the late-answer class of DE "Geister" (Bali-Kino, drift seed 8), whose own family title
  // asks the model took the listing in before.
  "the drift replay's worker" should "hold a new listing out of its model until the gate's asks are answered, then take it in" in {
    val Geister(run, clock, core, arriving, booted) = geisterSlice()
    val gated = gatedWorkerWithArrivalsHeld(run, clock, booted, arriving)
    arriving.foreach(l => withClue(l.key)(gated.model.held(l.key) shouldBe None))
    gated.inputGate.heldNew.map(_.newest.key).toSet shouldBe core
    gated.project()
    gated.answered()
    thePoint {
      arriving.foreach(l => withClue(l.key)(gated.model.held(l.key) shouldBe Some(l)))
      gated.inputGate.heldNew shouldBe empty
    }
  }

  it should "take in a scrape's newer version over the held one its answers made ready in the same step" in {
    // the held version promoted ahead of the scrape and the scrape's own newer version of that key, both handed the model:
    // the first kept, the model took the stale one -- the worker's drain promotes it a drain earlier, then takes the newer
    val Geister(run, clock, core, arriving, booted) = geisterSlice()
    var answered = false
    val readiness = new services.identity.ListingReadiness {
      def awaiting(listing: services.identity.measures.Listing): Set[services.identity.vocabulary.Question] =
        if (answered) Set.empty else Set(services.identity.vocabulary.Question.VenuePage(listing.key))
      def ask(listing: services.identity.measures.Listing, questions: Set[services.identity.vocabulary.Question]): Unit = ()
    }
    val worker = new IdentityDrift.Worker(run.readsAt(clock), seed = 8, gatePercent = 100, clock, gating = _ => readiness)
    worker.boot(booted); worker.project()
    val first = arriving.head
    worker.scraped(Seq(first))
    worker.model.held(first.key) shouldBe None
    val newer = first.copy(year = Some(first.year.fold(1999)(_ + 1)))
    answered = true
    worker.scraped(Seq(newer))
    thePoint {
      worker.model.held(first.key) shouldBe Some(newer)
    }
  }

  // The gate's questions read ahead side by side (IdentityDrift.GateQuestions): a pass is handed what was read ahead, so the
  // stage is asked each listing's questions once a pass -- the pass asked them all again, a whole resolve of each listing's
  // TMDB candidates every time (a third of the US replay's model thread, 2026-11-30 profile)
  "the gate's questions" should "be asked of the stage once a listing a pass, read ahead, and afresh outside a pass" in {
    val run     = new IdentityDrift.SliceRun(Path.of("test/resources/fixtures/drift-slices/de/bali-kino-geister-2e6e9eaa"))
    val (a, b)  = (run.listings(0), run.listings(1))
    val asked   = new tools.Collected[services.identity.measures.Listing]
    val ask: services.identity.measures.Listing => Set[services.identity.vocabulary.Question] =
      listing => { asked += listing; Set(services.identity.vocabulary.Question.VenuePage(listing.key)) }
    val questions = new IdentityDrift.GateQuestions(atOnce = 4)
    val inPass = questions.ahead(ask, Seq(a, a))(Seq(a, a, b).map(questions.of(ask)))
    inPass shouldBe Seq(a, a, b).map(l => Set(services.identity.vocabulary.Question.VenuePage(l.key)))
    asked.toSeq shouldBe Seq(a, b)                       // a read ahead once, b (not read ahead) asked by the pass
    questions.of(ask)(a)                                  // outside a pass: asked afresh, nothing held past its pass
    thePoint {
      asked.toSeq shouldBe Seq(a, b, a)
    }
  }

  it should "be read ahead for every listing the replay worker's gate reads in a scrape's pass" in {
    val Geister(run, clock, core, arriving, booted) = geisterSlice()
    val gated = gatedWorkerWithArrivalsHeld(run, clock, booted, arriving)
    thePoint {
      gated.inputGate.heldNew.map(_.newest.key).toSet shouldBe core
      gated.gateQuestions.readAheadCount.get should be >= arriving.size.toLong
      gated.gateQuestions.askedInPass.get shouldBe 0L
    }
  }

  it should "take every version in at once with the gate off (WorkerWiring.modelReadiness returning Always)" in {
    val Geister(run, clock, core, arriving, booted) = geisterSlice()
    val worker = new IdentityDrift.Worker(run.readsAt(clock), seed = 8, gatePercent = 100, clock,
      gating = _ => services.identity.ListingReadiness.Always)
    worker.boot(booted); worker.project()
    worker.scraped(arriving)
    thePoint {
      arriving.foreach(l => withClue(l.key)(worker.model.held(l.key) shouldBe Some(l)))
    }
  }

  // A crashed replay (an OOM, a kill) prints no verdict line; scripts/identity-slice reports that as NO VERDICT, not RED.
  "the replay's verdict line" should "name RED and CLEAN apart, in the form scripts/identity-slice reads" in {
    thePoint {
      IdentityDrift.verdictLine(red = true) shouldBe "## DRIFT VERDICT: RED"
      IdentityDrift.verdictLine(red = false) shouldBe "## DRIFT VERDICT: CLEAN"
    }
  }

  // The flip-unification design's stage 1: every flip names why each of its moves happened, so a red names its class
  // without a manual trace (the red notebook's ask on #629)
  "a flip's cause" should "be the inputs a faithful move followed, or lag" in {
    import IdentityDrift.Cause
    Cause.of(faithful = true, answered = true, listings = false) shouldBe "answer"
    Cause.of(faithful = true, answered = false, listings = true) shouldBe "population"
    Cause.of(faithful = true, answered = true, listings = true) shouldBe "answer+population"
    Cause.of(faithful = true, answered = false, listings = false) shouldBe "lag"     // nothing moved, yet the take did
    Cause.of(faithful = false, answered = true, listings = true) shouldBe "lag"      // the model took otherwise than a whole resolve
    val key  = models.ListingKey.Published("Kino", "Titans", None, Nil)
    def at(step: String, film: String) = services.identity.TakeFlips.Taken(step, services.identity.TakeFlips.Served(film, ""), moved = true)
    val flip = services.identity.TakeFlips.Flip(key, Vector(at("1 boot", "tmdb:1"), at("4 scrape", "none"), at("9 fill", "tmdb:1")))
    thePoint {
      Cause.ofFlip(flip, Map((key, "4 scrape") -> "population", (key, "9 fill") -> "answer")) shouldBe "population,answer"
      Cause.ofFlip(flip, Map((key, "4 scrape") -> "population")) shouldBe "population,unreproduced"
    }
  }

  // THE PROJECTION HOLDS ONLY THE BLANKING WRITES, PER CLUSTER (the owner, 2026-12-05; services.identity.BlankHolds): a
  // deploy starts a stage with no settled take, so a cluster a listing joins before its answers are filed waits, served no
  // film (R1) -- and the projection wrote that none over the film the site showed (prod: 614 UK listings unplaced on
  // deploys in 3 days). The replay serves what the site shows, as the worker's projection writes it: the old film until
  // the cluster settles, then the settled take, each listing moving at most once.
  "a rules deploy that a joiner arrives at" should "serve the waiting cluster the film the site showed, never none in between" in {
    val run    = new IdentityDrift.SliceRun(Path.of("test/resources/fixtures/drift-slices/de/zeise-kinos-do-you-love-me-350d1711"))
    val clock  = new MutableClock(run.slice.recordedAt)
    val worker = new IdentityDrift.Worker(run.readsAt(clock), seed = 8, gatePercent = 100, clock)
    val joiner = run.listings.find(l => l.venue == "Zeise Kinos" && l.rawTitle == "Do You Love Me").get
    worker.boot(run.listings.filterNot(_.key == joiner.key))
    val before  = IdentityDrift.takesOf(worker.settled())
    val members = before.collect { case (key, t) if key.rawTitle == joiner.rawTitle && t.film == "tmdb:1518801" => key }.toSet
    members should not be empty
    // deployed with new rules, the joiner's answers not filed yet: the cluster waits on no film
    worker.gate.open.set(false); worker.docs.open.set(false)
    worker.deploy(outrule = true)
    worker.scraped(Seq(joiner))
    val step    = worker.pendingServed.size
    val decided = IdentityDrift.takesOf(worker.project())
    members.foreach(key => withClue(key)(decided(key).film shouldBe "none"))
    worker.pendingServed.drop(step).collect { case p if members(p.key) => p.key -> p.film }.toMap shouldBe members.map(_ -> "tmdb:1518801").toMap
    // filed: it settles, and no member served none on the way
    worker.settled()
    thePoint {
      worker.flips.unsteady(IdentityDrift.byAnswers).filter(u => members(u.key)).map(_.line) shouldBe empty
      worker.flips.flips.filter(f => members(f.key)).map(_.line) shouldBe empty
    }
  }
}
