package services.movies

import java.util.concurrent.atomic.AtomicReference
import models.StoredMovieRecord

import services.titles.TitleNormalizer

import tools.SpecClock.given

import tools.SpecTimeouts

import controllers.MovieControllerService
import models.{Cinema, CinemaMovie, City, Country, MovieRecord, ScrapeAttempt, ListingKey, ShowtimesDigest}
import org.mongodb.scala.MongoClient
import org.scalatest.{BeforeAndAfterAll, Failed, Outcome}
import org.scalatest.exceptions.TestFailedException
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.TakeJudgements
import services.scrapes.{MongoScrapeArchiveRepository, ScrapeArchiveRepository}
import tools.{Alongside, ArchiveReplayWiring, ConvergenceDiagnostics, ConvergenceStorage, CorpusCoverage, CorpusFixture, CorpusProvenance,
  CountryScrapeCorpus, IdentityLookupSweep, ChurnLedger, EnrichmentCache, EnrichmentFreshness, FileEnrichmentCacheStore, FilmCoverageDiff,
  FixpointPass, MissingFixtures, PhaseTimer, ProdCoverageBaseline, ProdFilm, ProdFilms, RunFilm, SameThreadExecutionBudget, ServedCorpusInvariants,
  ServedFinding, ServedFindings, TestWiring, ConvergenceKnownIssues}

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Random, Try}
import services.cinemas.common.ListingLedger
/**
 * The per-country fixpoint guard. `ReScrapeIdempotencySpec` asks this question of
 * Poland against the recorded HTTP corpus; this asks it of a country's OWN
 * catalogue and country-scoped title rules, driven from `cinema_scrapes`.
 *
 * Deliberately asserts NOTHING about which films or showtimes come out — a
 * generated corpus has no business claiming a repertoire. It asserts only the
 * shape of the pipeline's behaviour over time:
 *
 *   1. the first settle after boot CONVERGES — a further settle changes no key,
 *      moves no film's cinemas, folds no row and writes nothing;
 *   2. identical re-scrape ticks are CHURN-FREE — no film re-keyed, merged or
 *      split, on any tick;
 *   3. the corpus reaches an emission-free FIXPOINT — two consecutive ticks with
 *      zero persisted writes, within a bounded number of ticks. A pipeline that
 *      oscillates (the square-wave class of bug) never gets there, so the bound
 *      is the discriminator;
 *   4. NOTHING IS SILENTLY LOST: every cinema, every showtime and every film the
 *      archive holds comes out the far end, in the rows the web would render;
 *   5. and it is ORDER-INDEPENDENT: several independent passes, each taking the
 *      cinemas in a different random order AND each cinema's films in a different
 *      random order, land on byte-identical `movies` records, byte-identical
 *      `screenings`, and a byte-identical rendered read model;
 *   6. every archived LISTING is served under the one film that holds it, and the read
 *      model serves nothing the archive did not list (`ServedCorpusInvariants`) — the
 *      per-listing form of 4, which a set of `(cinema, start)` pairs cannot express;
 *   7. and the NEXT DAY lands: the one tick whose input moves (films leave, gain venues,
 *      a venue fails, one comes back empty), because every claim above replays identical
 *      input and cannot tell an idempotent pipeline from one that ignores re-scrapes.
 *
 * Each country runs in its OWN JVM — one spec class per country, one CI leg each —
 * so the legs parallelise across CI runners. Every leg builds its storage and
 * wiring with its own country's `TitleNormalizer`.
 *
 * Every collection is a real, throwaway MongoDB (`ConvergenceStorage`), never a tunnel:
 * the corpus comes from a recorded fixture, and the enrichment answers from a recorded
 * fixture tree with a remembered-verdict cache beside it.
 *
 * ENRICHMENT is always on the path, replayed so that what a pass sees is fixed rather
 * than whatever the live services felt like saying that minute. A real `TMDB_API_KEY` is
 * required and checked before the run starts, because without one nothing resolves and
 * the leg would spend an hour proving a fixpoint over a corpus with no metadata in it.
 */
abstract class CountryConvergenceBehaviour(
  country: Country,
  /**
   * Which recorded corpus to replay: the country's whole catalogue, or the ~100-film
   * SAMPLE captured beside it.
   *
   * The sample leg exists to fail FAST. These assertions are the only ones that can
   * see a whole class of enrichment regression — a fallback chain that turned a 404
   * into an outage cost every country its Metacritic and Rotten Tomatoes ladders, and
   * nothing else in the suite noticed — but the full legs take 12 to 73 minutes to
   * say so, and the UK's is the one most likely to be cancelled on a budget. A
   * hundred films exercise the same code on the same shapes in a couple of minutes,
   * so the matrix runs them first and the long legs only start once they are green.
   *
   * Everything else is identical. The sample is not a weaker experiment: it runs the
   * same fixpoint, order-independence, no-loss and production-band assertions over a
   * smaller corpus, so a failure means the same thing here as there.
   */
  corpusKey: String,
  /**
   * The runaway guard on the order-independence replay — see [[ParallelReplays]].
   *
   * Per-country for the same reason the CI budgets are: the passes cost what the
   * country's corpus costs, and one shared constant is a trap re-armed for whoever
   * grows next. Keep it just under the suite-step ceiling of the job that runs this
   * country's replays, so an overrun FAILS the step (which publishes a report) rather
   * than cancelling the job (which does not).
   */
  replayGuard: FiniteDuration = ParallelReplays.DefaultWithin
) extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.SuiteConfiguration with tools.OutlivesSuiteDeadline {

  /** Which recorded corpus this leg replayed, against the one its last green leg did —
   *  set once the corpus is read. Every failure carries its verdict, so a red leg says up
   *  front whether the DATA moved under it (run 35948292875's UK leg went red on new data
   *  and was bisected through commits first). */
  private val corpusProvenance = new AtomicReference[Option[Alongside.Started[CorpusProvenance]]](None)
  override def withFixture(test: NoArgTest): Outcome =
    super.withFixture(test) match {
      case Failed(e: TestFailedException) =>
        corpusProvenance.get.flatMap(p => Try(p.join()).toOption)
          .fold(Failed(e))(p => Failed(e.modifyMessage(_.map(m => s"$m\n${p.verdict}"))))
      case other => other
    }

  /**
   * Set when the leg is HERMETIC (`KINOWO_CONVERGENCE_HERMETIC=true`), and shared by the
   * boot and every replay pass: the wiring's network leaf refuses every request and records
   * it here. Hermetic is how every leg that renders a VERDICT runs — dispatched, nightly,
   * on a branch — because a verdict that depends on Cinemeta answering, a Metacritic
   * timeout or a free-tier OMDb quota is a flake, not a verdict. Only the recording legs
   * (`Record scrape fixtures`) run without it, and they are what writes the tree.
   */
  private lazy val missingFixtures: Option[MissingFixtures] =
    Option.when(ArchiveReplayWiring.hermeticIn(harness))(new MissingFixtures)

  /** Which corpus this leg replays against its last green one's, read BESIDE the boot: the diff
   *  parses the green leg's whole corpus, ~7 s of the US recording's critical path before its first
   *  scrape (run 37111868620), for a verdict nothing reads until the boot is done or a claim fails. */
  private def readCorpusProvenance(rows: Seq[models.ArchivedScrape]): Unit =
    corpusProvenance.set(Some(Alongside.start(s"corpus-provenance-$corpusKey")(CorpusProvenance.of(corpusKey, rows, harness))))

  /** Reported ONCE, by whichever of the shared boot and the order-independence replays gets there first. */
  private val provenanceReported = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** `markdown` as a paragraph of the CI job's summary page, where there is one. */
  private def appendToStepSummary(markdown: String): Unit =
    harness.stepSummaryFile.foreach(summary => Try(java.nio.file.Files.writeString(summary.value, markdown + "\n\n",
      java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)))

  private def reportCorpusProvenance(): Unit =
    corpusProvenance.get.filter(_ => provenanceReported.compareAndSet(false, true)).map(_.join()).foreach { provenance =>
      info(s"${country.displayName}: ${provenance.verdict}")
      appendToStepSummary(provenance.markdown(corpusKey))
    }

  /** A hermetic leg replays a tree the PIPELINE recorded. The model's own identity lookups are in it, but
   *  a film the model matches and the pipeline did not is enriched (external ids, ratings, images) through
   *  requests the tree never held. Those gaps cost ratings, not identity, and no recorder records the
   *  model's enrichment yet — so they are REPORTED here, at the end of the run, never fatal: failing every
   *  claim on them would leave the build measuring nothing about the model. */
  override def afterAll(): Unit = {
    // Replays still running — their test timed out, or never ran — still name gaps and write their databases: waited
    // for, bounded, before the list is written and the databases closed under them.
    OrderReplays.settle(orderReplays.get, replayGuard + 5.minutes)
    // What the next leg's `fill` row fetches (country-convergence-leg.yml).
    missingFixtures.foreach(_.writeRefetches(MissingFixtures.refetchListOf(java.nio.file.Paths.get(fixtureRoot.of(fixtureDirectory)))))
    // A recording's expired answers no failed refetch took back: nothing asks for them after the run.
    if !replaysRecording then EnrichmentFreshness.discardShelf(java.nio.file.Paths.get(fixtureRoot.of(fixtureDirectory)))
    missingFixtures.filterNot(_.isEmpty).foreach { m =>
      val report = s"${country.displayName} (identity model): enrichment the pipeline's tree does not hold, " +
        s"so these films went unrated here —\n${m.report(fixtureDirectory)}"
      println(report)
      appendToStepSummary(s"```\n$report\n```")
    }
    // What this leg asked each external service, for the job summary and Prometheus (scripts/ci/ci_http_calls.py).
    Try(tools.CiHttpCalls.write())
    // A comparison job opened no store (it replays nothing, and holds no TMDB key to open the enrichment one with).
    if harness.orderPassIn.isEmpty then {
      enrichmentCacheStore.close()
      passStorages.toSeq.foreach(p => Try(p.close()))
      storage.close()
    }
    super.afterAll()
  }

  /**
   * Where this run keeps the state it makes claims about: a real MongoDB when
   * `MONGODB_URI` names one, memory otherwise. CI names one, so the persistence layer
   * — codecs, keyset-paged full scans, side-collection writes — is on the path the
   * assertions run over; a local run gets whichever it asks for.
   *
   * Every assertion is identical across the two. That is the point: if a claim holds in
   * memory and not in Mongo, the difference IS the finding, and until now the suite
   * could not produce it because the database was never there to disagree.
   */
  private lazy val storage: ConvergenceStorage =
    ConvergenceStorage.fromConfiguration(configuration, s"convergence-$corpusKey", TitleNormalizer.forCountry(country),
      MovieChangeStream.Debounce.forCountry(country))

  /** The per-pass databases, so `afterAll` can drop them. Each is isolated; none may
   *  outlive the run. */
  private val passStorages = new tools.Collected[ConvergenceStorage]

  /**
   * This country's enrichment cache — the one thing in this suite that deliberately
   * OUTLIVES the run.
   *
   * Everything else here is thrown away: the corpus is rebuilt from a committed fixture
   * every time, which is exactly right for data whose whole purpose is to be
   * reconstructed identically. The enrichment answers are the opposite — expensive to
   * obtain, and the only way the enrichment fields can take part in a fixpoint claim at
   * all. So they live in a directory INSIDE the fixture tree, which travels between runs
   * in the release asset the leg publishes, and expire on [[EnrichmentFreshness.Ttl]].
   *
   * There is no Mongo option any more, and no URI to point anywhere. The cache began in
   * a `convergence_test` database reachable only over a `flyctl proxy`, and that tunnel
   * caused every serious failure this suite has had: three legs cancelled at the
   * 75-minute ceiling paying a 5-second server-selection timeout per cache miss, a
   * preload that never once completed inside its 120-second ceiling, and a local run
   * that spent its whole sweep logging `not authorized`. A directory beside the fixtures
   * needs no cluster, no credential and no proxy, and is warm on the next run by
   * construction.
   *
   * Requires a real `TMDB_API_KEY`, and says so HERE rather than letting the run find
   * out. Without a key `TmdbClient.search` short-circuits before it reaches any fetch, so
   * neither the tree nor the cache can rescue it: the leg resolves exactly zero and dies
   * at `requireEnrichmentReached` — after scraping, folding and projecting a whole
   * country to prove nothing. The keyless run used to be a supported mode, with the cache
   * simply absent and the enrichment assertion excused along with it.
   *
   * Pass the key inline from the Touch ID vault, and only that key — never the vault's
   * `MONGODB_URI`, which is production's:
   *
   * {{{
   *   scripts/convergence-local.sh pl     # restores the pair, reads the key from the vault
   * }}}
   *
   * The run prints the preload count and the hit/fill split, so whether it was warm is
   * never a guess.
   */
  private lazy val enrichmentCacheStore: FileEnrichmentCacheStore = {
    if configuration.tmdbApiKey.isEmpty then
      throw new IllegalStateException(
        s"TMDB_API_KEY is not set, so ${country.displayName} would resolve nothing: TmdbClient.search " +
        "short-circuits on a missing key without reaching the fixture tree at all. Pass it inline — " +
        "TMDB_API_KEY=\"$(secrets get movies TMDB_API_KEY)\" — or run scripts/convergence-local.sh <code>.")
    // A hermetic run never expires a remembered verdict: freshness is the RECORDING run's
    // job, and an entry that ages out between the recording and a replay of it would turn
    // into a refused fetch the recording never saw.
    val beside = FileEnrichmentCacheStore.beside(fixtureRoot, fixtureDirectory)
    if replaysRecording then new FileEnrichmentCacheStore(beside, FileEnrichmentCacheStore.NeverExpires)
    else new FileEnrichmentCacheStore(beside)
  }

  /** The tree is replayed as recorded — nothing in it expires and a remembered failure is replayed,
   *  never asked again — on a HERMETIC leg, and on a GAP-FILL one (`KINOWO_CONVERGENCE_FILL_ONLY`),
   *  which differs only in fetching live, and recording, what the tree lacks instead of refusing it.
   *  Only a recording leg re-asks and ages the tree. */
  private lazy val replaysRecording: Boolean = missingFixtures.isDefined || harness.gapFill.value

  /** On a gap-fill leg, every pass's live fetches answered once between them: passes run side by
   *  side and would otherwise each ask the live web, which need not answer twice alike. */
  private lazy val sharedLive: Option[tools.SharedLiveAnswers] = Option.when(harness.gapFill.value)(new tools.SharedLiveAnswers)

  /** The order passes' TMDB bodies, each parsed once between them ([[tools.SharedJsonBodies]]): they
   *  read the same tree in lockstep, and each parsed every film record it asked for itself. */
  private lazy val passBodies: tools.SharedJsonBodies = new tools.SharedJsonBodies

  /** The same tree [[ArchiveReplayWiring]] replays and records into, asked the same way,
   *  so the cache lands BESIDE the corpus it belongs to rather than beside whichever
   *  directory this file happened to name. */
  private lazy val fixtureDirectory: String = ArchiveReplayWiring.fixtureDirectory(country, harness)

  /** Where that tree lives — the repository's own unless KINOWO_FIXTURE_ROOT names another;
   *  resolved here, the suite being the run's root, and handed to everything that reads it. */
  private lazy val fixtureRoot: settings.FixtureRoot = harness.fixtureRoot

  /** Age the recorded responses out before anything reads them, so a rating captured
   *  once isn't replayed for ever. The verdict cache expires itself on read; this is the
   *  half nothing used to expire at all. Shelved, not deleted: a site that fails the refetch
   *  keeps its previous answer ([[tools.ExpiredFixtureFallback]]). */
  private lazy val expireStaleFixtures: Int =
    // Never in a hermetic run, for the reason the store above never expires: the tree it
    // replays is the one the recorder left, whole, however old.
    if replaysRecording then 0
    else step("expireStaleEnrichment")(
      EnrichmentFreshness.prune(java.nio.file.Paths.get(fixtureRoot.of(fixtureDirectory))))

  /**
   * ONE cache for every replay in the suite, preloaded whole before the first of
   * them boots. Shared deliberately: the order-independence test drives three
   * concurrent passes over the same corpus, and three private caches would let them
   * each fill the same URL from the live service — any disagreement between those
   * answers would read as an order-dependence that isn't one.
   *
   * The preload is NOT skipped when the fixture tree is present, though it was, on
   * the reasoning that the tree already holds the answers. It holds the answers that
   * ARRIVED. `RecordingHttpFetch` writes down a successful fetch; a 404 is not a
   * successful fetch, and roughly half a country's films never resolve to a TMDB id
   * and still cost three or four rating-slug guesses apiece that all miss. Those are
   * the entries only a cache has ever held — and with the preload skipped and the
   * Mongo cache unreachable, every one of them was re-asked live, paced and
   * single-file, on every run. A profile of a 22-minute Poland leg finds its one
   * application thread parked in `RealHttpFetch.getBytes` in all 15 samples, and the
   * fixture tree five files larger at the end than at the start.
   */
  private lazy val enrichmentCache: EnrichmentCache = {
    val store   = enrichmentCacheStore
    val expired = expireStaleFixtures
    if expired > 0 then
      info(s"${country.displayName}: expired $expired recorded response(s) past their lifetime (at most " +
           s"${EnrichmentFreshness.Ttl.toDays}d) — they refetch and record fresh, or come back where the site fails")
    // Successes are never persisted here: `RecordingHttpFetch` already writes every
    // response into the fixture tree and the tree is consulted first, so a copy in the
    // cache could not be read — it only made the artifact three times larger. What the
    // cache is for is the half the tree cannot hold, the remembered FAILURES.
    //
    // Transient failures are RECORDED by a recording run and REPLAYED by a hermetic one: the
    // recording is only a complete record of what the pipeline asked if it holds the
    // requests that failed as well as those that answered.
    val cache  = new EnrichmentCache(store, _root_.tools.Stopwatch.System, persistSuccesses = false,
      transients = if replaysRecording then EnrichmentCache.Transients.Replayed else EnrichmentCache.Transients.Recorded)
    val loaded = step("preloadEnrichmentCache")(cache.preload())
    info(s"${country.displayName}: enrichment cache preloaded with $loaded entries from ${store.root}")
    cache
  }

  /** Independent random-order passes compared against each other. Three is enough to
   *  catch an order dependency, and they run CONCURRENTLY, so the count costs contention
   *  rather than wall clock.
   *
   *  It is no longer what keeps the heaviest country inside its leg's budget — the
   *  United States, at 4,304 venues, does not fit whatever this is set to, because each
   *  pass re-pays the serial whole-corpus scrape the boot has already paid once. That
   *  country runs these replays in a CI job of its own; see [[OrderIndependence]]. */
  private val Passes = 3

  /** The passes this run replays: every one, or the subset a SPLIT order row names
   *  (`KINOWO_CONVERGENCE_ORDER_PASSES`) when one row of all three runs past the leg's
   *  10-minute budget. A pass keeps its seed whichever row replays it, and each row must
   *  hold two, since a pass is only ever compared with the others in its own row:
   *  overlapping rows (`0,1` and `1,2`) still hold every pass to the same corpus.
   *
   *  ONE PASS PER ROW (`KINOWO_CONVERGENCE_ORDER_PASS_OUT`): a row replays its one pass and writes the corpus out, and
   *  the comparison job (`KINOWO_CONVERGENCE_ORDER_PASS_IN`) reads the two passes its row names and compares them here,
   *  as the row that replayed both did. */
  private lazy val passes: Seq[Int] = harness.orderPasses.fold(0 until Passes: Seq[Int]) { chosen =>
    val least = if harness.orderPassOut.isDefined then 1 else 2
    require(chosen.indices.distinct.sizeIs >= least && chosen.indices.forall(i => i >= 0 && i < Passes),
      s"KINOWO_CONVERGENCE_ORDER_PASSES names ${chosen.indices.mkString(",")}: a row needs $least distinct pass(es) of 0..${Passes - 1}")
    chosen.indices.distinct
  }

  /** Fixed, so an order-dependent regression fails the same way every run rather
   *  than surfacing as a flake. */
  private val OrderSeed = 0x2026_07_28L

  /** The instant the rendered rows are taken at. Pinned so a row can never differ
   *  between passes merely because the wall clock moved mid-test — the corpus's
   *  showtimes are all after it, so every pass renders the same window.
   *
   *  It used to fall back to a hard-coded 2026-08-01 — right for the GENERATED corpus,
   *  which built its showtimes around a fixed day. That corpus is gone (a run without a
   *  real one is refused by `requireCorpusFixture`), and the constant with it: applied to
   *  a real dump it put the whole repertoire in the past and emitted nothing, which is
   *  how 12 venues were once reported as "never reach the read model". */
  private lazy val renderAt: LocalDateTime =
    realScrapeRows.flatMap(_.films).flatMap(_.showtimes).map(_.dateTime).minOption
      .map(_.toLocalDate.atStartOfDay)
      .getOrElse(throw new IllegalStateException(
        s"${country.displayName}'s corpus holds no showtimes at all, so there is no instant to render at."))

  private def keySet(w: ArchiveReplayWiring): Set[(String, Option[Int])] =
    w.movieCache.snapshot().map(r => (r.title, r.year)).toSet

  private def cinemasByFilm(records: Seq[StoredMovieRecord]): Map[String, Set[String]] =
    records.map(r =>
      r.id.value -> r.record.cinemaData.keySet.map(_.displayName)).toMap

  /** How many showtimes each film is holding, per film id.
   *
   *  Counted off the RECORDS, and via `slotShowtimeCount` rather than
   *  `showtimes.size`, so the number is right in both storage shapes: with showtimes
   *  embedded (what this harness builds today) it counts the list, and under the
   *  production read-split — where a resident slot has been through
   *  `ShowtimesDigest.stripForCache` and holds `Nil` — it counts the digest instead of
   *  reading 0 for every cinema. The same trap made the scrape depth guard dead code in
   *  production while its specs passed; a count that only works in the test's shape
   *  would be the identical mistake one layer up.
   *
   *  Deliberately NOT read from `w.screeningsRepository`: this harness never writes it
   *  (see the note on the order-independence axis below), so a check sourced there would
   *  compare two empty maps and pass on any corpus at all. */
  private def showtimesByFilm(records: Seq[StoredMovieRecord]): Map[String, Int] =
    records.map(r =>
      r.id.value ->
        r.record.cinemaData.values.map(ShowtimesDigest.slotShowtimeCount).sum).toMap

  /** Films that held showtimes in `before` and hold NONE in `after` — the shape a
   *  consolidation leaves behind when it moves a film's cinemas somewhere its showtimes
   *  don't follow. A row emptied this way still counts as a film, keeps its key and its
   *  cinema set, and renders as a title with nothing under it. */
  private def emptiedFilms(before: Map[String, Int], after: Map[String, Int]): Seq[String] =
    before.toSeq.filter { case (id, had) => had > 0 && after.getOrElse(id, 0) == 0 }
      .sortBy(_._1).map { case (id, had) => s"$id lost all $had showtime(s)" }

  /** ONE seeded archive + booted corpus, shared by the convergence test and the
   *  no-loss test.
   *
   *  Both want the same thing — this country's archive replayed and settled, with
   *  the read model projected — and booting it twice doubled the leg for nothing.
   *  That is not free at this scale: Germany replays 1,533 venues and ~18k
   *  listings per boot, and five boots per leg is what pushed its CI job past the
   *  45-minute ceiling.
   *
   *  Safe to share by construction, the same argument `ReScrapeIdempotencySpec`
   *  makes: the convergence test asserts the corpus is a FIXPOINT — a further
   *  settle changes nothing and identical re-scrapes write nothing — so whichever
   *  test runs first hands the other exactly the state it expected. Merge counts
   *  are read as deltas inside each test, so a no-op pass cannot pollute the
   *  other's baseline. The database is dropped when the suite ends. */
  /** The shared boot's clock. Starts where every harness clock does (`TestWiring`'s fixed
   *  instant), so the boot and every first-day claim see exactly what they always saw; only
   *  the next-day test moves it, as production's clock moves between two days' scrapes. */
  private lazy val clock = new tools.MutableClock(TestWiring.FixedInstant)

  /** Day one's input-changing writes and enrichment asks, in order (`NextDayReask`). */
  private lazy val dayOneAsks = new NextDayReask.Recorder(using services.evidence.LatestTitleYear.of(clock))

  private lazy val shared: (ArchiveReplayWiring, ScrapeArchiveRepository) = {
    val archive = storage.archive
    val seeded  = seedArchive(archive)
    val w       = replayWiring(archive)
    // Before the boot: the next-day leg names, for an unchanged film it finds rewritten, the day-one write no re-ask followed.
    w.movieCache.onResident(dayOneAsks.resident)
    withClue(s"the archive round-trip lost cinemas: seeded $seeded, replayed ${w.cinemaScrapers.size}\n") {
      w.cinemaScrapers.size shouldBe seeded
    }
    info(s"${country.displayName}: storage — ${storage.describe}")
    info(s"${country.displayName}: $seeded cinemas replayed from cinema_scrapes, " +
         s"${w.archivedListings.values.map(_.size).sum} film listings")
    val sweep = startIdentityLookupSweep(w)
    bootSettled(w)
    // Every replayed venue must LAND: the claims below are all "nothing changed", which a
    // venue that threw satisfies by never arriving.
    withClue(s"${w.scrapeFailures.size} venue(s) threw while ${country.displayName} booted, so nothing below " +
             s"says anything about them:\n  ${w.scrapeFailures.asScala.take(8).mkString("\n  ")}\n") {
      w.scrapeFailures.asScala shouldBe empty
    }
    reportCorpusProvenance()
    sweep.foreach(running => info(s"${country.displayName}: identity resolver lookups — ${running.join()}"))
    info(s"${country.displayName}: " + missingFixtures.fold("RECORDING run — requests the tree lacks are fetched live and recorded")(
      m => s"HERMETIC run — ${m.size} request(s) the recorded tree could not answer"))
    // Read by `convergence-publish`: a RECORDING leg pins its tree as the hermetic pair only
    // once every request of the boot was answered or remembered. `println`, not `info`, so
    // it is in the log even when the suite is killed later.
    println(s"[${country.code}] ${CountryConvergenceBehaviour.BootComplete}")
    reportBootedCorpus(w)
    (w, archive)
  }

  /** The shared boot's wiring over `archive`, which is in memory: the leg no longer needs a Mongo at all.
   *
   *  The corpus used to be READ from `cinema_scrapes`, so routing it back through a real collection put the archive's
   *  BSON round-trip on the path for free. The corpus now comes from a fixture file, so that round-trip tests
   *  `MongoScrapeArchiveRepository`'s codecs rather than anything about the corpus — and `ScrapeArchiveIntegrationSpec`
   *  already owns exactly that, plus the keyset page-boundary case. The "content is never replaced by nothing" rule
   *  lives in `ScrapeArchiveRepository.record` ABOVE the storage seam, so the in-memory implementation still exercises it. */
  private def replayWiring(archive: ScrapeArchiveRepository): ArchiveReplayWiring =
    new ArchiveReplayWiring(country, archive, Some(enrichmentCache), storage, fixtureDirectory, fixtureRoot, missingFixtures, configuration.env, sharedLive) {
      override lazy val clock: java.time.Clock = CountryConvergenceBehaviour.this.clock
      override lazy val freshnessStore = dayOneAsks.asking(storage.freshness)
      override def recordedRetained: Seq[services.identity.measures.Listing] = CountryConvergenceBehaviour.this.recordedRetained
      override def recordedTmdbAnswers: Option[tools.ProdLookupInputs.Captured] = CountryConvergenceBehaviour.this.recordedTmdbAnswers
    }

  /** The identity resolver's per-listing query set (docs/design/identity-resolver.md §9), only when
   *  asked for (`KINOWO_IDENTITY_LOOKUPS`): a RECORDING leg files every answer into the tree it then
   *  pins; a hermetic leg asked for it names each gap below. A hermetic verdict leg is not asked: the
   *  gaps it could name are lookups no claim of the leg rests on, and the boot and the replays still
   *  have every request THEY make refused by name.
   *
   *  BESIDE the boot, not after it: the sweep reads the corpus's listings and asks the lookups,
   *  never a row the boot writes, so nothing it does waits on the boot or moves it — and after the
   *  boot it was 35 s of the US recording's critical path (run 37111868620), on the cores the
   *  boot's Mongo-bound drains leave idle. Joined before the boot is declared complete. */
  private def startIdentityLookupSweep(w: ArchiveReplayWiring) =
    Option.when(IdentityLookupSweep.enabledIn(harness)) {
      // Timed like every other phase: in a recording leg it is minutes of live lookups.
      Alongside.start(s"identity-sweep-${country.code}")(
        step("identityLookupSweep")(IdentityLookupSweep.over(w, threads = IdentityLookupSweep.LookupThreads)))
    }

  /** ONE read of the corpus for all four of these, not one each.
   *
   *  They describe the SAME post-boot state — coverage, coverage conditioned on a
   *  tmdbId, the films that resolved to nothing, and the floor that refuses a run
   *  which resolved none — so four reads could only ever agree, and they arrive at
   *  the moment the leg holds the most: the replayed corpus, the enrichment cache,
   *  and the read model this boot has just reloaded. `findAll` here is every film
   *  WITH its slots and showtimes, which on the United States is the whole 5,031-venue
   *  programme; materialising it four times over is what turned that peak into 45
   *  seconds above 70% GC and an OOM before the first assertion. */
  private def reportBootedCorpus(w: ArchiveReplayWiring): Unit = {
    val booted = w.movieRepository.findAll()
    info(s"${country.displayName}: enrichment cache after boot — ${enrichmentCache.statistics}")
    info(s"${country.displayName}: enrichment coverage — ${enrichmentCoverage(booted)}")
    info(s"${country.displayName}: ratings given a tmdbId — ${ratingsGivenTmdbId(booted)}")
    info(s"${country.displayName}: unresolved — ${unresolvedFilms(booted)}")
    requireEnrichmentReached(booted)
  }

  /**
   * A run must actually have enriched something. Unconditionally: every run has a tree to
   * replay and a live chain behind it, so "nowhere to ask" is not a state any more.
   *
   * The coverage line above was informational, and that let the suite pass green
   * having proved nothing: with the TMDB key gated on the wrong condition, a leg
   * resolved 0 of 892 films and all three specs still passed — the fixpoint holds
   * trivially over a corpus with no metadata in it. This is also where a missing
   * `TMDB_API_KEY` now lands: the key is the one input nothing can replay around, and a
   * keyless run resolves exactly zero.
   *
   * Deliberately a floor of ONE rather than a ratio. Any real collapse — a missing
   * key, a stale tree, a resolver that stopped answering — lands at exactly zero,
   * and a ratio would need re-tuning per country as each corpus drifts, which is how
   * a guard becomes a flake and then gets deleted.
   */
  private def requireEnrichmentReached(corpus: Seq[StoredMovieRecord]): Unit = {
    val resolved = corpus.count(_.record.tmdbId.isDefined)
    withClue(s"${country.displayName} resolved NOTHING — ${enrichmentCoverage(corpus)}. " +
             s"A fixpoint over an unenriched corpus proves nothing; check TMDB_API_KEY is " +
             s"readable from the working directory: ") {
      resolved should be > 0
    }
  }

  /**
   * Refuse to run without this country's recorded corpus.
   *
   * There used to be a silent fallback to the GENERATED corpus, and it cost eleven runs
   * and a wrong diagnosis. The generated titles are synthetic — "Long ogród", "Der lange
   * podróż + spotkanie z twórcami" — so TMDB matches none of them and every row concludes
   * `tmdbNoMatch`. That is correct behaviour on nonsense input, but it reads exactly like
   * a broken enrichment pipeline: I chased a "poisoned" fixture tree that was in fact
   * accurately caching negatives for films that do not exist, and deleted 8,306 valid
   * entries doing it.
   *
   * A leg without a corpus is not a weaker version of this suite, it is a different
   * experiment wearing its name: the fixpoint it proves is over a repertoire nobody ships.
   * So it fails, and says what is missing and how to produce it.
   */
  private def requireCorpusFixture(): Unit =
    withClue(CorpusFixture.missingMessage(corpusKey, country.code)) {
      CorpusFixture.exists(corpusKey) shouldBe true
    }

  /** How far each enrichment source actually got across the settled corpus.
   *
   *  Printed on every run, and legible as a ladder — a source can only reach the rows
   *  the source above it resolved, so a collapse between two rungs localises which
   *  resolver stopped answering.
   */
  /** How many unresolved titles the report names before truncating. Enough to spot a
   *  pattern (a banner family, a language, a decoration) without burying the run's other
   *  findings; the total is always reported. */
  private val UnresolvedFilmsReported = 400

  /** The stored records in a stable order — the same snapshot the settle assertion
   *  takes, so a churn tick can be diffed against itself with `CorpusDiff.records`. */
  private def recordSnapshot(w: ArchiveReplayWiring): Seq[StoredMovieRecord] =
    w.movieRepository.findAll().sortBy(r => (r.title, r.year.map(_.toString).getOrElse("")))

  /** The WHOLE corpus's enrichment, counted per source — the ladder, over every film
   *  the replay built. Unlike the band below this is not compared against anything, so
   *  it stays over all records: a film the archive still carries and prod no longer
   *  screens is exactly as informative about whether a resolver is answering. */
  private def enrichmentCoverage(corpus: Seq[StoredMovieRecord]): String = {
    val records = corpus.map(_.record)
    val counts  = CorpusCoverage.of(records)
    s"${counts.films} films — tmdbId ${counts.tmdbId}, tmdbNoMatch ${records.count(_.tmdbNoMatch)}, " +
    s"imdbId ${counts.imdbId}, imdbRating ${counts.imdbRating}, " +
    s"filmwebRating ${counts.filmwebRating}, metascore ${counts.metascore}, " +
    s"rottenTomatoes ${counts.rottenTomatoes}"
  }

  /** How far this run may sit from production on any one axis before it is a
   *  regression rather than noise.
   *
   *  5% of prod's own share, not 5 percentage points: an axis prod resolves 97% of
   *  and one it resolves 42% of should not get the same absolute licence.
   *
   *  Measured before it was chosen. On the day the baseline was first recorded every
   *  axis of all three countries sat within ~2.5%, so 5% is a doubling of the observed
   *  spread rather than a number picked to make today pass — which is what keeps this
   *  a regression detector instead of a snapshot of one afternoon. */
  private val ProdTolerance = 0.05

  /** Whether production is still PROJECTING this country — i.e. whether the
   *  baseline the band scores against is a live reference or a headstone.
   *
   *  Derived from the country's `webUrl` rather than a per-spec flag, because that
   *  is already this codebase's single "is this country deployed" lever
   *  (`Country.switchable` reads the same field). Restoring a country therefore
   *  re-arms its band automatically, with no second switch to remember.
   *
   *  Why it has to exist at all: when a country's worker is stopped, `cinema_scrapes`
   *  and the read model freeze at the SAME instant — but not at the same POINT. The
   *  archive keeps every scrape the worker had recorded, including the ones it had
   *  not yet folded, so the replay legitimately projects more films than prod ever
   *  emitted. Germany froze at 103 replayed against 84 projected: 22.6% out of a 5%
   *  band, and constant, because neither side moves again. That is not the pipeline
   *  regressing — it is the reference being gone, and no honest tolerance makes it
   *  pass. The band is SKIPPED there rather than widened; widening it would blind
   *  the countries that still have a live baseline, which is the opposite of what
   *  this assertion is for. Every other claim in this suite scores the run against
   *  the ARCHIVE, needs no live production, and keeps running for every country. */
  protected def productionIsLive: Boolean = country.webUrl.isDefined

  /** Ratings coverage CONDITIONED on having resolved a tmdbId.
   *
   *  The headline counts conflate two different failures. A film with no tmdbId has
   *  nothing to look a rating up by, so it drags every rating count down without saying
   *  anything about the rating sources; a film that HAS a tmdbId and still has no rating
   *  is a different problem entirely — the source refused, 404'd, or was never asked.
   *  Reporting the conditional rate separates "we could not identify the film" from "we
   *  identified it and could not rate it", which is the difference between chasing title
   *  rules and chasing an HTTP failure. */
  private def ratingsGivenTmdbId(corpus: Seq[StoredMovieRecord]): String = {
    val resolved = corpus.map(_.record).filter(_.tmdbId.isDefined)
    if resolved.isEmpty then "no films resolved a tmdbId"
    else {
      def rate(label: String, predicate: MovieRecord => Boolean): String = {
        val n = resolved.count(predicate)
        f"$label $n%d (${100.0 * n / resolved.size}%.1f%%)"
      }
      s"of ${resolved.size} films WITH a tmdbId — " + Seq(
        rate("imdbId", _.imdbId.isDefined),
        rate("imdbRating", _.imdbRating.isDefined),
        rate("filmwebRating", _.filmwebRating.isDefined),
        rate("metascore", _.metascore.isDefined),
        rate("rottenTomatoes", _.rottenTomatoes.isDefined)).mkString(", ")
    }
  }

  /** The FILMS that resolved to nothing, named.
   *
   *  The counts above say how big the gap is and nothing about what it is made of, and
   *  the per-row resolution logging is actively misleading as a substitute: a film with
   *  several decorated rows ("X", "Cykl Y: X", "X + spotkanie z reżyserem") logs a
   *  no-match for each row that failed while the film itself resolved through another,
   *  so counting log lines overstates the gap and points at titles that are already
   *  fine. Chasing that cost a round of rules aimed at rows whose films had resolved.
   *
   *  Sorted and capped so the report stays diffable between runs rather than dumping a
   *  few hundred lines; the count is always reported in full. */
  private def unresolvedFilms(corpus: Seq[StoredMovieRecord]): String = {
    val unresolved = corpus
      .filter(_.record.tmdbId.isEmpty)
      .map(stored => stored.year.fold(stored.title)(year => s"${stored.title} ($year)"))
      .sorted
    val shown = unresolved.take(UnresolvedFilmsReported)
    s"${unresolved.size} film(s) with no tmdbId" +
      (if unresolved.isEmpty then "" else s"; first ${shown.size}: ${shown.mkString(" | ")}")
  }

  /** Boot the corpus to the steady state production reaches — projections until one is taken and writes
   *  nothing — and get it into the read model. */
  private def bootSettled(w: ArchiveReplayWiring): Unit = {
      step("bootCutover")(w.bootCutover())
      // Production projects on an interval, and the first projection's films are enriched after it
      // (an IMDb year can complete a yearless film's key), which the next one takes in — as the
      // pipeline boot's conclude pass completes rows its settle made. The boot settles to that steady
      // state, bounded, and says how long it took: a model that never gets there fails the claims.
      val further = step("settleCutover")(settleToRest(w))
      info(s"${country.displayName}: identity projection at rest after " +
        (if further < 0 then s"MORE than ${CutoverSettleProjections + 1} projections" else s"${further + 2} projection(s)"))
      step("project")(tools.WholeReconcile(w.readModelSweeper))
      step("reloadReadModel")(w.webReadModel.reload())
    }

  /** A leg lands every scrape through the production runner into the
   *  identity model's listing intake and decides its films by projection, so every claim below is
   *  asked of the new model: there is no staging, settle or reaper pass to run. Each venue is
   *  re-scraped — submitted in `rnd`'s order, landed side by side as production lands them
   *  (`landCutover`) — and a venue whose scrape throws is recorded in `failures`. */
  private def rescrapeCutover(w: ArchiveReplayWiring, rnd: Random, failures: tools.Collected[String]): Unit = {
    step("  landing")(w.landCutover(rnd.shuffle(w.cinemaScrapers.toList))(failure => { failures += failure; () }))
    w.projectIdentity()
    ()
  }

  /** One settle of whichever model decides this country's films: the pipeline's periodic pair
   *  (`settle()` then `canonicalizeBySanitize()`), or — on a cut-over leg — an identity
   *  projection over what the intake holds (repeated only through a shrink's grace). A fixpoint claim re-applies THIS, so it asks the
   *  deciding model whether it is at rest, never the other one whether it agrees. */
  /** Projections after the boot's first that a cut-over boot may take to reach rest: enough for the agreement to read
   *  every model take at its budget an apply (`AgreementStage.CorrectionsPerApply`, 200) — the US's 2,024 (run 563) take
   *  eleven — with the enrichment's own few on top. */
  private val CutoverSettleProjections = 16

  /** Projections until one is at rest -- taken, writing nothing, nothing queued -- at most [[CutoverSettleProjections]]:
   *  how many it took after the first, or -1 when none was. The boot settles so, and each order pass after its landing:
   *  a pass compared one projection in compared whatever its enrichment had filed by then -- PL #798's "Tajemnica
   *  śpiewających ptaków" served provisional in one of two passes over the same order, an answer filed after that
   *  pass's last projection and before the other's. */
  private def settleToRest(w: ArchiveReplayWiring): Int =
    Iterator.continually(w.projectIdentity()).take(CutoverSettleProjections).indexWhere(_.atRest)

  private def settleOnce(w: ArchiveReplayWiring): Unit = {
      // A projection that would drop more than ProjectionGuard's share of the films is REFUSED, and
      // accepted once it has been refused `Grace` projections running — which production's
      // projection interval reaches on its own. A day that withdraws films is exactly that shrink, so
      // the settle projects through the grace, as the interval would, and no further.
      Iterator.continually(w.projectIdentity()).take(services.identity.ProjectionGuard.Grace + 1).find(_.refused.isEmpty)
      ()
    }

  /**
   * Announce a phase to STDOUT as it starts and finishes, with its duration.
   *
   * `println`, not `info`: ScalaTest buffers `info` until the test COMPLETES, so a
   * leg that spends twenty minutes booting a country prints nothing at all until it
   * is over — and a CI log with a twenty-minute silence is indistinguishable from a
   * hang. That ambiguity cost real time this week, twice: once on a leg that was
   * genuinely wedged on a dead tunnel, once on a leg that was working fine. The
   * elapsed time is what separates the two, so it goes to the stream that flushes.
   */
  /** Shared with the harness's own phases (`TestWiring.projectIdentity`), so a run's timings
   *  all read the same way whichever layer emitted them. */
  private def step[A](label: String)(body: => A): A = PhaseTimer.timed(country.code, label)(body)

  /**
   * A REAL `cinema_scrapes` collection to replay instead of the generated corpus,
   * when `KINOWO_CONVERGENCE_SCRAPES_URI` (+ `_DB`) names one.
   *
   * The generated corpus encodes the flap-prone title SHAPES but no real film, so
   * enrichment can only ever refuse it: every generated row carries
   * `director = Seq("Some Director")`, which sends resolution down the
   * director-walk branch and guarantees a miss whatever the title says. Pointing
   * the suite at a production dump is what lets the enrichment fields carry weight
   * — real titles, real years, real directors.
   *
   * Read-only: the rows are copied into the run's own isolated archive and the
   * source is never written to, so a live mirror can safely be the source.
   */
  private lazy val realScrapeSource: Option[ScrapeArchiveRepository] =
    harness.convergenceScrapesUri.map { uri =>
      // Tuned for the tunnel — see TunnelTunedUri. Without it a proxy restart costs
      // 30s of server selection per attempt and the corpus read stalls at 0% CPU.
      val database = MongoClient(tools.TunnelTunedUri(uri.value)).getDatabase(
        harness.convergenceScrapesDatabase.fold(country.mongoDb)(_.value))
      new MongoScrapeArchiveRepository(Some(database))
    }

  /**
   * The real corpus, read ONCE and shared by everything that needs it.
   *
   * Read ONCE, because the read is expensive and doing it twice — as an earlier
   * version did, separately for the render instant and for the seeding — doubles a
   * whole-collection round trip for nothing.
   *
   * It FAILS LOUDLY when the result is empty. The archive's reads are best-effort
   * by design — a failure is logged and yields nothing — which is right for the
   * production archive, where a scrape must not die because its side-record didn't
   * save, and exactly wrong for a corpus source. A failed read is not data: an
   * empty corpus would let the suite pass having verified nothing. That guard is
   * what turned Germany's silent "0 venues, 0 listings" into a diagnosis, and it
   * stays even though the read underneath it is now sound.
   */
  /** The recording's capture of the listings prod's model kept for their facts alone, beside its corpus
   *  ([[tools.ProdRetained]]): the model's input beyond the listings billed, resumed at its take-up as prod's is. None
   *  for a generated corpus, or a recording made before the capture. */
  private lazy val recordedRetained: Seq[services.identity.measures.Listing] =
    if !CorpusFixture.exists(corpusKey) then Nil
    else {
      val kept = tools.ProdRetained.readIn(CorpusFixture.pathFor(corpusKey).getParent, country.code)
      info(s"${country.displayName}: ${kept.size} kept listing(s) recorded beside the corpus")
      kept
    }

  /** The recording's capture of prod's TMDB store, beside its corpus ([[tools.ProdLookupInputs]]): what a leg replaying a
   *  recording answers its model from first, as prod's model answered it. A recording leg asks the tree alone, so the
   *  tree it writes holds every answer its own model read. None for a generated corpus, or a recording made before the
   *  capture. */
  private lazy val recordedTmdbAnswers: Option[tools.ProdLookupInputs.Captured] =
    if !replaysRecording || !CorpusFixture.exists(corpusKey) then None
    else {
      val captured = tools.ProdLookupInputs.readFrom(CorpusFixture.pathFor(corpusKey).getParent.getParent, country.code)
      info(s"${country.displayName}: prod's TMDB store " + captured.fold("not recorded beside the corpus")(c => s"recorded beside the corpus: ${c.render}"))
      captured
    }

  private lazy val realScrapeRows: Seq[models.ArchivedScrape] =
    if CorpusFixture.exists(corpusKey) then {
      // The checked-in corpus. Preferred over the live read whenever it exists: it
      // needs no tunnel, costs milliseconds, and — unlike prod — does not move
      // under the test. Prod drifts as venues rescrape (the same Polish corpus
      // measured 7,044, then 7,055, then 7,063 listings inside an hour), so a
      // divergence found against the live read could not be re-examined afterwards.
      val rows = step("readCorpusFixture")(CorpusFixture.read(corpusKey))
      info(s"${country.displayName}: replayed ${rows.size} archived scrapes from ${CorpusFixture.pathFor(corpusKey)}")
      readCorpusProvenance(rows)
      rows
    } else fetchAndCaptureCorpus

  /** Fall back to FETCHING the corpus from a live archive, and write the fixture on
   *  the way through so the next run does not have to.
   *
   *  Self-healing rather than a chore: a country with no fixture yet, or one whose
   *  fixture was deliberately deleted to refresh it, pays the tunnel once and
   *  leaves the file behind. */
  private def fetchAndCaptureCorpus: Seq[models.ArchivedScrape] = realScrapeSource.toSeq.flatMap { source =>
    val known = CountryScrapeCorpus.cinemasOf(country).toSet
    val rows  = step("fetchCorpusFromArchive")(
      source.findAll().filter(row => known.contains(row.cinema) && row.films.nonEmpty))

    if rows.isEmpty then
      throw new IllegalStateException(
        s"KINOWO_CONVERGENCE_SCRAPES_URI is set but ${country.displayName}'s cinema_scrapes read came back " +
        s"empty across all ${known.size} of the catalogue's cinemas. The archive's reads are best-effort — a " +
        "failure is logged and yields nothing — so this is far more likely a slow or dropped connection " +
        "than a genuinely empty archive, and seeding an empty corpus would let the suite pass having " +
        "verified nothing.")

    // Only a COMPLETE read is worth capturing — the guard above already refused an
    // empty one, and a short read would bake a truncated corpus into the repo.
    val CorpusFixture.Written(path, jsonBytes) = CorpusFixture.write(corpusKey, rows)
    info(s"${country.displayName}: read ${rows.size} archived scrapes from ${known.size} catalogue cinemas — " +
         s"captured ${jsonBytes / 1048576} MB of JSON to $path " +
         s"(${java.nio.file.Files.size(path) / 1048576} MB gzipped); future runs replay it without a tunnel")
    rows
  }

  /** Seed the archive with this country's corpus, exactly as a real scrape would
   *  have filed it — through `ScrapeAttempt`, so the archive's own "content only"
   *  rule and its BSON round-trip are both on the path to the pipeline. */
  private def seedArchive(archive: ScrapeArchiveRepository): Int = {
    // A committed fixture is enough on its own — it must NOT need a live source
    // configured alongside it. Dispatching on `realScrapeSource` alone meant a
    // checked-in corpus was silently ignored unless the tunnel env var happened to be
    // set too, which is backwards: the fixture exists precisely so a run needs no
    // tunnel.
    if !CorpusFixture.exists(corpusKey) && realScrapeSource.isEmpty then requireCorpusFixture()
    seedFromRealScrapes(archive)
  }

  /** Copy the real `cinema_scrapes` dump in. Already restricted to the cinemas this
   *  country's catalogue still knows (see [[realScrapeRows]]) — a dump can outlive a
   *  venue, and `ArchiveReplayWiring` drops what the catalogue no longer lists, which
   *  would otherwise make the seeded/replayed counts disagree for a reason that isn't
   *  loss. */
  private def seedFromRealScrapes(archive: ScrapeArchiveRepository): Int = {
    val rows = realScrapeRows
    // Concurrent, with a bounded pool: each venue is an independent `replaceOne` on
    // its own `_id`, so there is no ordering between them, and sequentially they are
    // 282-1,533 round-trips of latency for no reason. Deliberately still through
    // `record` rather than a bulk write — that is what keeps the archive's own
    // "content is never replaced by nothing" rule and its BSON round-trip on the
    // path, which is the entire reason the corpus goes through Mongo at all.
    step(s"seed ${rows.size} venues into the archive") {
    val pool = java.util.concurrent.Executors.newFixedThreadPool(8)
    try {
      given ec: scala.concurrent.ExecutionContext = scala.concurrent.ExecutionContext.fromExecutor(pool)
      scala.concurrent.Await.result(scala.concurrent.Future.traverse(rows) { row =>
        scala.concurrent.Future(archive.record(ScrapeAttempt(
        cinema          = row.cinema,
        city            = row.city.orElse(Cinema.cityOf(row.cinema)),
        at              = row.lastSuccess.map(_.at).getOrElse(Instant.parse("2026-07-28T06:00:00Z")),
        listingComplete = row.lastSuccess.exists(_.listingComplete),
        films           = row.films
        )))
      }, SpecTimeouts.Run)
    } finally pool.shutdown()
    }
    // `println`, not `info`: the order replays seed their own archive on a thread of their own,
    // beside whichever test is running (see `runTests`).
    println(s"[${country.code}] seeded from REAL cinema_scrapes — ${rows.size} venues, " +
            s"${rows.map(_.films.size).sum} listings, rendering at $renderAt")
    rows.size
  }

  s"the ${country.displayName} pipeline" should
    "converge on the first settle and stay churn-free under identical re-scrapes" in {
    {
      val (w, _) = shared

      // ── 1) The settle is a fixpoint of itself ────────────────────────────────
      val before        = keySet(w)
      // ONE read of the stored films for every axis below — the US corpus is ~1 s a read, and the
      // axes describe the same state, so separate reads could only ever agree.
      val recordsBefore = recordSnapshot(w)
      val cinemasBefore = cinemasByFilm(recordsBefore)
      val screeningsBefore = w.screeningsRepository.findAll()
      val showtimesBefore  = showtimesByFilm(recordsBefore)
      info(s"${country.displayName}: ${showtimesBefore.count(_._2 > 0)} of ${showtimesBefore.size} films hold " +
           s"${showtimesBefore.values.sum} showtime(s)")
      // The axis this suite already carries for `screenings` compares two empty maps and
      // has passed on every corpus since it was written. An empty-board check sourced from
      // a corpus that holds no boards would be the same nothing, so say out loud that this
      // one has something to measure — and fail if that ever stops being true.
      withClue(s"the ${country.displayName} showtime axis has gone VACUOUS — not one film in the " +
               "settled corpus holds a showtime, so nothing below can detect an emptied board: ") {
        showtimesBefore.values.sum should be > 0
      }
      info(s"${country.displayName}: settled corpus of ${before.size} films")
      before should not be empty

      val emissions = new AtomicInteger(0)
      // WHICH films each write hit, not just how many: "2 persisted write(s)" with the records
      // coming out identical named nothing to look at (US full, recording 36196248365).
      val written = new java.util.concurrent.ConcurrentLinkedQueue[String]()
      w.movieRepository.watchChanges(
        r  => { emissions.incrementAndGet(); written.add(s"upsert '${r.title}' (${r.year.fold("—")(_.toString)}) id=${r.id}"); () },
        id => { emissions.incrementAndGet(); written.add(s"delete id=$id"); () })

      step("settle")(settleOnce(w))

      val after        = keySet(w)
      val recordsAfter = recordSnapshot(w)
      val cinemasAfter = cinemasByFilm(recordsAfter)
      val screeningsAfter = w.screeningsRepository.findAll()
      withClue(
        s"a settle on a settled ${country.displayName} corpus moved keys: " +
          s"APPEARED=${(after -- before).take(8).mkString(", ")} " +
          s"VANISHED=${(before -- after).take(8).mkString(", ")}\n") {
        after shouldBe before
      }
      val moved = (cinemasBefore.keySet ++ cinemasAfter.keySet)
        .filter(k => cinemasBefore.get(k) != cinemasAfter.get(k))
      withClue(
        s"a settle on a settled ${country.displayName} corpus MOVED cinemas on ${moved.size} film(s):\n" +
          moved.take(6).map(k =>
            s"  $k lost=${cinemasBefore.getOrElse(k, Set.empty) -- cinemasAfter.getOrElse(k, Set.empty)} " +
            s"gained=${cinemasAfter.getOrElse(k, Set.empty) -- cinemasBefore.getOrElse(k, Set.empty)}").mkString("\n") + "\n") {
        moved shouldBe empty
      }
      // Keys and cinema sets say the SHAPE is unchanged; these say the DATA is.
      // A settle that rewrote a synopsis, a runtime, or a slot's showtimes in
      // place would leave every key and every cinema set exactly where it was.
      withClue(s"a settle on a settled ${country.displayName} corpus CHANGED the stored records:\n" +
               s"${CorpusDiff.records(recordsBefore, recordsAfter, "before", "after")}\n") {
        recordsAfter shouldBe recordsBefore
      }
      // VACUOUS while this harness builds `movies` without the read-split — both maps are
      // empty, exactly as on the order-independence axis below. Kept so the axis is already
      // wired the day the split's write protocol is traced in; the showtime check that
      // follows is the one that actually holds today, because it counts off the records.
      withClue(s"a settle on a settled ${country.displayName} corpus CHANGED the screenings:\n" +
               s"${CorpusDiff.slots(screeningsBefore, screeningsAfter, "before", "after")}\n") {
        screeningsAfter shouldBe screeningsBefore
      }
      // A projection consolidates by MOVING a film's cinemas — onto another film, or under a
      // new key. Each of those is a rename, and a rename that doesn't carry the showtimes leaves
      // the film holding none: still a row, still keyed, still listing its cinemas, with
      // an empty board. Records-equality above would catch it here, but it says nothing
      // about the ticks below, and this is the axis that names WHICH film emptied.
      val emptiedBySettle = emptiedFilms(showtimesBefore, showtimesByFilm(recordsAfter))
      withClue(s"a settle on a settled ${country.displayName} corpus emptied film(s) of every " +
               s"showtime:\n${emptiedBySettle.take(8).mkString("\n")}\n") {
        emptiedBySettle shouldBe empty
      }
      withClue(s"a settle on a settled ${country.displayName} corpus wrote " +
               s"${emissions.get} time(s) — it should have had nothing to do\n") {
        emissions.get shouldBe 0
      }

      // ── 2+3) Identical re-scrapes are churn-free and reach a fixpoint ─────────
      val settledKeys = before
      val rnd      = new Random(0x2026_07_28L)
      val churn    = mutable.ListBuffer.empty[String]
      val keyDrift = mutable.ListBuffer.empty[String]
      val perTick  = mutable.ListBuffer.empty[Int]
      // A FIXED two ticks, both of which must be completely clean. The bounded
      // search this replaced ("keep ticking until two consecutive quiet ones,
      // give up after twelve") could not tell a corpus that never moved from one
      // that thrashed for ten ticks and then went quiet — and the whole question
      // is whether the FIRST identical re-scrape is already a no-op. The second
      // tick is there to catch a two-state oscillation, not to grant slack.
      (1 to 2).foreach { t =>
        val emissionsBeforeTick = emissions.get
        // Snapshot the records so a tick that writes can say WHAT it wrote. The count
        // alone gives you nothing to check a hypothesis against — it cost two rounds of
        // work on causes that turned out to leave the count at exactly 31.
        val recordsBeforeTick   = recordSnapshot(w)
        val showtimesBeforeTick = showtimesByFilm(recordsBeforeTick)
        written.clear()
        // On Mongo, the oplog says which collection and which fields each write touched —
        // the only way to see a write whose stored record reads back unchanged.
        val tickWrites          = storage.corpusWrites()
        val failures     = new tools.Collected[String]
        step(s"tick $t")(rescrapeCutover(w, rnd, failures))
        if !failures.isEmpty then
          churn += s"tick $t: ${failures.size} venue(s) FAILED to land their identical re-scrape, so the tick " +
                   s"proves nothing about them:\n  ${failures.toSeq.take(6).mkString("\n  ")}"
        val emissionsDelta = emissions.get - emissionsBeforeTick
        val keysNow  = keySet(w)
        val recordsAfterTick = recordSnapshot(w)
        val appeared = keysNow -- settledKeys
        val vanished = settledKeys -- keysNow

        perTick += emissionsDelta
        if emissionsDelta != 0 then {
          import scala.jdk.CollectionConverters.*
          val named = written.asScala.toSeq.distinct
          churn += s"tick $t: $emissionsDelta persisted write(s) — an identical re-scrape must write nothing" +
                   (if recordsAfterTick == recordsBeforeTick then
                      " (the stored records came out IDENTICAL — the write changed nothing, so this is a " +
                      "re-write of unchanged data, not a corpus still moving)"
                    else s"\n${CorpusDiff.records(recordsBeforeTick, recordsAfterTick, s"before-tick$t", s"after-tick$t")}") +
                   named.take(8).map("\n  " + _).mkString +
                   tickWrites.map(_.describe(20)).filter(_.nonEmpty).map("\n  " + _.replace("\n", "\n  ")).getOrElse("")
        }
        tickWrites.foreach(_.close())
        if appeared.nonEmpty then keyDrift += s"tick $t: keys APPEARED: ${appeared.take(8).mkString(", ")}"
        if vanished.nonEmpty then keyDrift += s"tick $t: keys VANISHED: ${vanished.take(8).mkString(", ")}"
        // A tick is a full re-scrape THEN a projection, which is exactly the sequence a
        // consolidation loop needs to close: the projection moves a film's cinemas off its
        // row, the re-scrape puts the listing back, and the next projection moves it again.
        // The merge counter above sees the movement, but a film left with an
        // empty board is invisible to it — it keeps its key, its cinemas and its
        // record — so count the boards themselves.
        val emptied = emptiedFilms(showtimesBeforeTick, showtimesByFilm(recordsAfterTick))
        if emptied.nonEmpty then
          churn += s"tick $t: ${emptied.size} film(s) came out of the tick with no showtimes at all — " +
                   s"a re-scrape and settle must not empty a film's board:\n  ${emptied.take(6).mkString("\n  ")}"
      }
      info(s"${country.displayName}: per-tick change-stream emissions: ${perTick.mkString(", ")}")

      // Key drift is asserted, not merely logged, and it is asserted in the SAME breath as
      // the churn so one run reports both. It used to be `info` on the reasoning that a key
      // cannot move without a write, so the emission count above already covered it. That
      // reasoning is wrong: the two read DIFFERENT STORES. `keySet` is the CACHE
      // (`movieCache.snapshot()`); `emissions` counts `movieRepository` change-stream
      // events. A re-key that lands in Caffeine and is never persisted — the settle and a
      // hydrate disagreeing about a row's DERIVED title, which is precisely what
      // `MovieCache.rehydrate` re-derives and then migrates — moves the key set with zero
      // emissions. Neither check subsumes the other, and drift is the more user-visible of
      // the two, because the cache is what the site renders from.
      //
      // One assertion rather than two consecutive ones, because ScalaTest stops at the
      // first failure: asserting them separately meant a corpus that both churned AND
      // drifted reported only the churn, and the drift — which names the films whose
      // IDENTITY moved — never even evaluated.
      val unsettled =
        (if churn.isEmpty then Nil else s"CHURN — a settled corpus must not re-fold or re-divert " +
          s"under identical re-scrape:\n${churn.mkString("\n")}" :: Nil) ++
        (if keyDrift.isEmpty then Nil else s"KEY DRIFT — a settled corpus must come out under the " +
          s"SAME row keys; an appearing or vanishing key is a film changing identity:\n" +
          s"${keyDrift.mkString("\n")}" :: Nil)

      withClue(s"${country.displayName} did not settle:\n${unsettled.mkString("\n\n")}\n") {
        unsettled shouldBe empty
      }

      // ── 4) One more FULL tick does no work on any axis ────────────────────────
      // The ticks above re-scrape and settle; production's tick also projects, sweeps the
      // TMDB re-try period and re-dispatches ratings, and each of those has shipped a way to
      // work over unchanged input (see `ChurnLedger`). `FixpointPass` runs all of it — once
      // to let the stages the ticks above skip take their first look, then once more, which
      // must write nothing to the corpus, re-key nothing, re-project nothing and re-ask
      // nothing. Writes are counted off the oplog: this storage is Mongo, whose change
      // stream delivers too late to count — and for the same reason each pass waits for the
      // cursors to go quiet, or the first pass's projections land in the ledgered one.
      FixpointPass.attachProjector(w)
      step("fixpoint pass")(FixpointPass.run(w))
      FixpointPass.awaitStreamsQuiet(w)
      //
      // A RECORDING leg (not hermetic) is the one exception, and only when the measured tick
      // itself went to the network: there the input is not identical by construction — a
      // detail page that failed live last tick (Cineworld's API answers runners 403 on and
      // off) is retried and may answer this time, and the film it fills is a real write. The
      // hermetic replay of the same recording is where this pass is a verdict; a recording
      // tick that made no live request is still held to it.
      val corpusWrites = storage.corpusWrites()
      try {
        val label = s"a further full tick over ${country.displayName}'s unchanged corpus"
        val liveRequests = FixpointPass.liveRequests(w)
        val ledger = FixpointPass.ledger(w, corpusWrites)
        val before = liveRequests()
        val moved  = ledger.churnOf { step("ledgered fixpoint pass")(FixpointPass.run(w)); FixpointPass.awaitStreamsQuiet(w) }
        val live   = liveRequests() - before
        if moved.nonEmpty && missingFixtures.isEmpty && live > 0 then
          info(s"$label moved while recording, after $live live request(s) — not a verdict here, " +
               s"the hermetic replay is:\n${ChurnLedger.describe(moved)}")
        else ledger.failIfMoved(label, moved)
      } finally corpusWrites.foreach(_.close())
    }
  }

  /** One whole-corpus pass in a seeded-random order, handing everything a
   *  divergence could hide in — the persisted film records, the per-slot
   *  screenings, and the rows the web would actually render — to `comparison`
   *  rather than returning it.
   *
   *  It submits rather than returns because the corpus is what the heap cannot
   *  afford `Passes` copies of; see [[CorpusComparison]] for the leg that died
   *  proving it. Everything up to `replayProject` stays concurrent.
   *
   *  Two orders are shuffled, because they fail differently. CINEMA order is the
   *  one production varies every tick (the reaper enqueues by due-time, not by
   *  catalogue position). FILM order WITHIN a cinema is the one a scraper varies
   *  whenever a site reorders its listing — and it decides which of a venue's two
   *  spellings of the same film reaches the shared slot key first, which is the
   *  seam the same-slot ping-pong rode in on.
   *
   *  `SameThreadExecutionBudget` pins enrichment to the calling thread so the
   *  only nondeterminism left is the seeded shuffle — otherwise a thread race,
   *  not an order dependency, would decide the outcome and the test would flake
   *  rather than fail. */
  private def replay(archive: ScrapeArchiveRepository, comparison: CorpusComparison, seed: Long): Unit = {
    val rnd = new Random(seed)
    // Its OWN Mongo database, one per pass. The passes run concurrently over the same
    // corpus, so they cannot share collections — but they no longer run in memory either.
    // That mattered: order-independence was the ONE claim never tested against real
    // persistence, so a divergence introduced by re-keys, upsert ordering or transaction
    // interleaving could not have been caught by the assertion written to catch exactly
    // that.
    // Short on purpose: the database name carries a pid and a nanosecond stamp, and
    // Mongo caps the whole thing at 63 characters.
    // The pass's own scope for the phase log, matching its database's suffix so a line
    // in the interleaved output of `Passes` concurrent replays names which pass wrote it.
    val scope = s"${country.code}p${seed - OrderSeed}"
    val passStorage = ConvergenceStorage.fromConfiguration(configuration, scope, TitleNormalizer.forCountry(country),
      MovieChangeStream.Debounce.forCountry(country))
    passStorages += passStorage
    val w = new ArchiveReplayWiring(country, archive, Some(enrichmentCache), passStorage, fixtureDirectory, fixtureRoot, missingFixtures, configuration.env, sharedLive,
        tmdbBodies = passBodies) {
      override lazy val backgroundBudget: tools.ExecutionBudget = new SameThreadExecutionBudget
      override def recordedRetained: Seq[services.identity.measures.Listing] = CountryConvergenceBehaviour.this.recordedRetained
      override def recordedTmdbAnswers: Option[tools.ProdLookupInputs.Captured] = CountryConvergenceBehaviour.this.recordedTmdbAnswers
    }
    landAndProject(w, rnd, scope)
    comparison.submit((seed - OrderSeed).toInt) { () => reloadedCorpus(w, scope, seed) }
  }

  /** The pass's cut-over landing, settled to rest and projected: what a boot's worker does before the web reads it. */
  private def landAndProject(w: ArchiveReplayWiring, rnd: Random, scope: String): Unit = {
    // A cut-over pass lands and projects through the identity model (see `rescrapeCutover`); a replayed
    // corpus has nothing that may legitimately fail to land, so a venue that throws fails the pass.
    {
      val failures = new tools.Collected[String]
      PhaseTimer.timed(scope, "replayCutover")(rescrapeCutover(w, rnd, failures))
      if !failures.isEmpty then fail(s"$scope: ${failures.size} venue(s) failed to land: ${failures.toSeq.take(5).mkString("; ")}")
    }
    // Compared at rest, as the boot is: the corpus production converges to, never one projection's interim state.
    if PhaseTimer.timed(scope, "replaySettle")(settleToRest(w)) < 0 then
      fail(s"$scope: the identity projection was not at rest after ${CutoverSettleProjections + 1} projections")
    // What each take left Pending awaits, for the log: an order divergence in `tmdbTake` names no question.
    CorpusDiff.awaiting(w.identityModel.current(5.minutes).toSeq.flatMap(_.resolution.decisions).map(decision =>
      decision.members.map(_.toString) -> decision.awaits.map(question =>
        // and what the question memory holds of it: a mark not yet due keeps the model from asking it live (PL #836/#851,
        // FilmRecord(263525), a TMDB 404, awaited in one pass of two)
        s"$question [memory: ${w.identityQuestionMemory.outcome(question).fold("none")(_.toString)}]"))).foreach(line => println(s"[$scope] pending: $line"))
    PhaseTimer.timed(scope, "replayProject")(tools.WholeReconcile(w.readModelSweeper))
  }

  /** Reload AND materialise: the step that allocates the corpus, so the one the comparison runs one-at-a-time (inside its lock). */
  private def reloadedCorpus(w: ArchiveReplayWiring, scope: String, seed: Long): ReplayCorpus = {
    PhaseTimer.timed(scope, "replayReloadReadModel")(w.webReadModel.reload())
    // Compared on the film's stored key, never its id — the id follows arrival
    // order by design (see [[OrderIndependentIds]]).
    val ids = OrderIndependentIds(w.movieRepository.findAll(), w.titleNormalizer)
    val records = ids.stableRecords
    val screenings = ids.screenings(w.screeningsRepository.findAll())
    val service = new MovieControllerService(w.webReadModel, w.clock)
    val rows = country.cities.sortBy(_.slug).flatMap(c => service.toSchedules(c, renderAt)).map(ids.row)
    val corpus = ReplayCorpus(records, screenings, rows)
    // A one-pass row: the comparison job compares this pass with its partner (ReplayCorpusFile proves the copy equal).
    harness.orderPassOut.foreach(out =>
      PhaseTimer.timed(scope, "replayWriteCorpus")(ReplayCorpusFile.writeVerified(corpus, ReplayCorpusFile.of(out.value, (seed - OrderSeed).toInt))))
    corpus
  }

  private val OrderTest = "come out identical — films, screenings and rendered rows — whatever order it arrives in"

  /** The order replays, once started. */
  private val orderStart = new tools.concurrent.SerialRunner
  private val orderReplays = new AtomicReference[Option[Alongside.Started[CorpusComparison]]](None)
  /**
   * The order-independence replays BESIDE the boot rather than after it.
   *
   * They share nothing the boot writes: their own archive (its own database, seeded from the same
   * corpus, so the next-day test's re-scrape of the boot's archive never reaches them), their own
   * database per pass, and a clock of their own. Run after the boot they were the second half of
   * every row that holds both — Poland's 195 s boot, then 356 s of replays (run 37546591704) — while
   * the boot, bound by Mongo round trips, kept two of the runner's four cores idle.
   *
   * Started only when this run includes the order test: a row that excludes it by tag (Germany's
   * and the United States' convergence rows) must not pay for replays nobody asserts on. And only in a
   * hermetic run ([[OrderReplays.besideTheBoot]]); a recording starts them when the test does.
   */
  override protected def runTests(testName: Option[String], args: org.scalatest.Args): org.scalatest.Status = {
    val included = OrderReplays.includes(args.filter, testName, orderTestName, tags, suiteId)
    if OrderReplays.besideTheBoot(hermetic = missingFixtures.isDefined, included = included) then
      { val _ = startOrderReplays() }
    super.runTests(testName, args)
  }

  private def orderTestName: String = s"the ${country.displayName} corpus should $OrderTest"

  private def startOrderReplays(): Alongside.Started[CorpusComparison] = orderStart.run {
    orderReplays.get.getOrElse {
      val started = harness.orderPassIn.fold(replayOrderPasses()) { in =>
        // The comparison job: the passes were replayed in rows of their own; fold their corpora in, in pass order.
        Alongside.start(s"order-compare-${country.code}") {
          val comparison = new CorpusComparison
          passes.sorted.foreach(i => comparison.submit(i)(() =>
            PhaseTimer.timed(s"${country.code}p$i", "readPassCorpus")(ReplayCorpusFile.read(ReplayCorpusFile.of(in.value, i)))))
          comparison
        }
      }
      orderReplays.set(Some(started))
      started
    }
  }

  private def replayOrderPasses(): Alongside.Started[CorpusComparison] =
    Alongside.start(s"order-replays-${country.code}") {
      val orderStorage = ConvergenceStorage.fromConfiguration(configuration, s"convergence-$corpusKey-order",
        TitleNormalizer.forCountry(country), MovieChangeStream.Debounce.forCountry(country))
      passStorages += orderStorage
      val archive = orderStorage.archive
      seedArchive(archive)
      // Concurrently: the passes are independent whole-corpus replays and running
      // them back-to-back made this the leg's long pole (three boots serially, on
      // top of the shared one). Same helper the fixture determinism specs use.
      //
      // Each pass folds ITSELF into `comparison` as it finishes rather than handing
      // a corpus back to be diffed afterwards, so only the baseline and the pass
      // being compared are ever resident. Everything before that stays concurrent;
      // only the materialise-and-diff tail is one-at-a-time. See [[CorpusComparison]]
      // for the leg that ran out of heap holding all three.
      val comparison = new CorpusComparison
      val _ = ParallelReplays(passes.map(i => OrderSeed + i.toLong), replayGuard)(replay(archive, comparison, _))
      comparison
    }

  s"the ${country.displayName} corpus" should
    OrderTest taggedAs OrderIndependence in {
    {
      // Started at the suite's start, beside the boot, when this run includes this test (`runTests`).
      val comparison = startOrderReplays().join(replayGuard + 5.minutes)
      reportCorpusProvenance()
      val reference = comparison.reference
      info(s"${country.displayName}: ${passBodies.describe}")
      info(s"${country.displayName}: ${passes.size} passes (${passes.mkString(",")}) over ${reference.records.size} films, " +
           s"${reference.screenings.values.map(_.size).sum} slots, ${reference.rows.size} rendered rows")
      reference.records should not be empty
      reference.rows    should not be empty
      // Every pass compared: a pass that never folded in would leave nothing to diverge, and pass as agreement.
      withClue(s"only ${comparison.folded} of ${passes.size} order passes reached the comparison: ")(comparison.folded shouldBe passes.size)
      // All three axes are real. This note used to say the screenings one was VACUOUS —
      // that `MongoConvergenceStorage` built `movies` without the `screenings`/`slots`
      // read-split, so the side collection was never written and two empty maps compared
      // equal on every pass. True when it was written (2026-07-31, when wiring the split
      // naively emptied the pipeline outright); no longer true since the split was wired
      // for real. The US leg's own info line prints 113,708 slots, which an empty map
      // cannot produce.

      val divergences = comparison.divergences
      // Name the seeds: each pass's arrival order is a pure function of its seed, so
      // quoting them makes a CI-only divergence reproducible on a laptop instead of
      // something you re-run and hope to see again.
      val seeds = passes.map(i => s"pass$i=0x${(OrderSeed + i.toLong).toHexString}").mkString(", ")
      // Every differing film to the diagnostics artifact; the log and the summary page get each axis' first lines,
      // which lead with which fields differ on how many films.
      val shown = if divergences.isEmpty then Nil else {
        val report = ConvergenceDiagnostics.write(s"$corpusKey-order", s"[$seeds]" +: divergences)
        val clipped = divergences.map { entry =>
          val lines = entry.linesIterator.toSeq
          (lines.take(DivergenceLinesShown) ++ Option.when(lines.sizeIs > DivergenceLinesShown)(
            s"…${lines.size - DivergenceLinesShown} more line(s) in $report (the job's convergence-diagnostics artifact)")).mkString("\n")
        }
        ConvergenceDiagnostics.summarise(s"$corpusKey-order", s"${country.displayName}: order-dependent divergences [$seeds]",
          clipped.flatMap(_.linesIterator))
        clipped
      }
      withClue(s"${divergences.size} order-dependent divergence(s) [$seeds]:\n${shown.mkString("\n")}\n") {
        divergences shouldBe empty
      }
    }
  }

  /**
   * What the pipeline identifies, against what PRODUCTION identifies for the same
   * repertoire.
   *
   * Every other assertion in this suite is self-referential: the corpus is a fixpoint
   * of itself, arrives order-independently, and loses nothing. All three hold
   * perfectly over a pipeline that has quietly stopped enriching — `requireEnrichmentReached`
   * exists because exactly that shipped, resolving 0 of 892 films with three specs
   * green. That guard is a floor of ONE, deliberately, so it catches a collapse and
   * nothing subtler. This is the assertion with an external reference: it fails when
   * the pipeline drifts away from what prod actually achieves, in either direction.
   *
   * BOTH directions, and the upward one is not paranoia. The harness's rating sweep
   * drove Filmweb for every country while production gates it to Poland, so the
   * German and British legs reported 972 and 1293 Filmweb ratings against prod's
   * zero — a fabricated number that read as enrichment. A one-sided band would have
   * called that a pass.
   *
   * The baseline ships with the corpus and is captured from the same connection at
   * the same instant (see `ProdCoverageBaseline`), so this needs no production
   * access and stays offline and reproducible like the rest of the suite.
   *
   * Being the assertion with an EXTERNAL reference is also the one way it can stop
   * being answerable: it is skipped, loudly, for a country production no longer
   * projects. See `productionIsLive` — that is a dead reference, not a wide one, so
   * the band itself is never relaxed and every live country is scored exactly as
   * before. A MISSING baseline still fails hard below; only a frozen one cancels.
   */
  s"the ${country.displayName} pipeline's coverage" should
    "stay within 5% of what production achieves on the same repertoire" in {
    {
      val (w, _) = shared
      val baseline = ProdCoverageBaseline.read(corpusKey).getOrElse(
        // Loud, not skipped. A silent pass here would restore precisely the failure
        // this assertion exists to catch: the suite reporting green while nothing
        // checks the numbers it produces.
        fail(s"no production coverage baseline for ${country.code} — it is captured beside the corpus, so " +
             s"re-record both:\n  gh workflow run \"Record scrape fixtures\""))

      info(s"${country.displayName}: production baseline recorded ${baseline.recordedAt} — " +
           s"${baseline.films} films, tmdbId ${baseline.tmdbId}, imdbId ${baseline.imdbId}, " +
           s"imdbRating ${baseline.imdbRating}, filmwebRating ${baseline.filmwebRating}, " +
           s"metascore ${baseline.metascore}, rottenTomatoes ${baseline.rottenTomatoes}")

      // Counted over the films a cinema was still SCREENING when the baseline was
      // captured — the same restriction `ProdCoverage` applies on the other side, and
      // for the mirror-image reason. Prod keeps a film's row after its last showtime
      // passes; the archive keeps a WHITE venue's last content-bearing scrape for as
      // long as it stays white. Counted whole, the replay was scoring its stale tail
      // against production's live one: Poland sat 31-40 films above prod on every run
      // for as long as the band existed, and crossed 5% on 2026-08-23 without anything
      // in the pipeline moving. See `CorpusCoverage`.
      val stored       = w.movieRepository.findAll()
      val corpus       = stored.map(_.record)
      // A CUT-OVER leg runs production's new model, so it is judged against that model's own
      // decisions for the same repertoire (its shadow run, recorded with the corpus); the
      // pipeline's band below is then how the new model compares with what production serves,
      // reported, not asserted — that is the cut-over gate's question, not this harness's.
      val againstShadow = baseline.shadow
      againstShadow.foreach { shadow =>
        val whole = CorpusCoverage.of(corpus)
        info(s"${country.displayName}: new model against production's new model (shadow run ${shadow.runAt}: " +
             s"${shadow.films} films, ${shadow.tmdbId} on TMDB) —\n  " + shadow.report(whole, ProdTolerance).mkString("\n  "))
      }
      val screeningAt  = CorpusCoverage.localise(baseline.recordedAt, country)
      val screening    = stored.filter(film => CorpusCoverage.isScreening(film.record, screeningAt))
      val mine         = CorpusCoverage.of(screening.map(_.record))
      info(s"${country.displayName}: counted over the ${mine.films} film(s) a cinema was still screening at " +
           s"$screeningAt — ${corpus.size - mine.films} of the corpus's ${corpus.size} had no showtime left " +
           s"by then, which is the tail production does not count either")

      // Judged by the SAME judgements on both sides. Production's worker withdraws the takes the judgements it
      // was last deployed with call wrong, the replay those main's call wrong (TakeJudgements.withdraw), so a
      // judgement main gained since production's deploy read as the replay's coverage loss: recording 3650's
      // Poland, "Przemytnicy" served as the 1985 film at three venues, judged wrong the day before — tmdbId 5.1%
      // under production (Verify scrape recording #2602) on main's deliberate withdrawal alone.
      val prodFilms   = ProdFilms.read(corpusKey)
      // Over the films both sides can take. A take a stage after production's model made (the agreement's, a poster
      // vote's, a fill's, a correction's: ProdFilms.takenPastTheModel) reads what a hermetic leg never replays, so it
      // is left out of BOTH sides — production's films and the run's at the same slots — and the shares compare one
      // population: Verify scrape recording #31's Poland read tmdbId 5.4% under production, most of it on 19 such takes.
      val pastModel   = prodFilms.fold(Seq.empty[ProdFilm])(ProdFilms.takenPastTheModel)
      val runSide     = ProdFilms.runSideOf(pastModel, screening.map(RunFilm.of))
      val compared    = screening.filterNot(film => runSide(film.id.value))
      if pastModel.nonEmpty then
        info(s"${country.displayName}: ${pastModel.size} of production's take(s) a stage after its model made, which a " +
             s"hermetic replay cannot make, are left out of both sides (with the run's ${runSide.size} film(s) at their slots) — " +
             pastModel.map(film => s"'${film.key}' tmdb ${film.tmdbId.mkString}").mkString(", "))
      val comparedMine = CorpusCoverage.of(compared.map(_.record))
      val judgedWrong = prodFilms.fold(Seq.empty[ProdFilm])(prod =>
        ProdFilms.judgedWrong(prod.diff(pastModel), compared.map(RunFilm.of), w.judged))
      if judgedWrong.nonEmpty then
        info(s"${country.displayName}: ${judgedWrong.size} of production's take(s) a hand judgement calls wrong, " +
             s"which the replay withdraws, are not counted as its coverage — " +
             judgedWrong.map(film => s"'${film.key}' tmdb ${film.tmdbId.mkString}").mkString(", "))
      val judgedBaseline = baseline.without(pastModel).withdrawing(judgedWrong)

      // Printed whether or not it passes. A band that only speaks when it breaks hides
      // an axis drifting TOWARDS the line — Poland's identification sat at 5.0% of a 5%
      // band while the rating axes it feeds were the ones failing.
      info(s"${country.displayName}: coverage against production${if againstShadow.isDefined then "'s pipeline (reported only)" else ""} —\n  " +
           ProdCoverageBaseline.report(comparedMine, judgedBaseline, ProdTolerance).mkString("\n  "))

      val offBand = againstShadow.fold(ProdCoverageBaseline.divergences(comparedMine, judgedBaseline, ProdTolerance))(
        _.divergences(CorpusCoverage.of(corpus), ProdTolerance))

      // WHICH films, on every run: the counts above say how far the run sits from production, this says on
      // which films and why — so a red band is read off the log, not reproduced locally.
      val filmByFilm = filmsAgainstProduction(w, screening, prodFilms, failing = offBand.map(_.takeWhile(_ != ' ')).toSet)
      filmByFilm.foreach(line => println(s"[${country.code}] $line"))

      // Reported above either way; only the ASSERTION is conditional. A country
      // whose worker is stopped has a frozen baseline that the replay can no
      // longer be scored against (see `productionIsLive`), so the numbers stay in
      // the log to eyeball and the leg keeps every other claim it makes.
      if !productionIsLive then
        cancel(
          s"${country.displayName} is not deployed, so its production baseline is frozen and this band " +
          s"cannot mean anything: prod stopped being projected while the archive kept the scrapes it had " +
          s"not yet folded, so the replay is expected to exceed it (currently ${offBand.size} axis/axes " +
          s"outside ${f"${100 * ProdTolerance}%.0f"}%). Every other assertion in this leg still ran. " +
          s"Restoring the country's webUrl re-arms this one.")

      withClue(
        s"${offBand.size} coverage axis/axes drifted from production by more than " +
        f"${100 * ProdTolerance}%.0f%%:\n${offBand.mkString("\n")}\n\n" +
        s"A regression here means this pipeline now identifies or rates less of the corpus than prod does " +
        s"(or MORE — a source prod does not run for this country). If prod itself moved, re-record the " +
        s"corpus and its baseline together.\n\nFilm by film:\n${filmByFilm.mkString("\n")}\n") {
        offBand shouldBe empty
      }
    }
  }

  /** How many lines of each order-dependent divergence the log shows; the diagnostics artifact holds them all. */
  private val DivergenceLinesShown = 60

  /** How many films a red band names in the log; the full report holds every one. */
  private val GapFilmsShown = 40

  /**
   * The band's numbers, film by film: production's screening films (`ProdFilms`, recorded with the corpus)
   * joined to the run's on their shared slot keys, each film the two differ on named with its listings,
   * production's id and the identity model's decision on it ([[FilmCoverageDiff]]). The summary — where the
   * film count goes and each axis' gap by cause — is returned for the log on every run; the films behind
   * the `failing` axes follow it, capped at [[GapFilmsShown]], and the whole account goes to the leg's
   * diagnostics artifact (`ConvergenceDiagnostics`).
   */
  private def filmsAgainstProduction(w: ArchiveReplayWiring, screening: Seq[StoredMovieRecord], prodFilms: Option[Seq[ProdFilm]],
                                     failing: Set[String]): Seq[String] =
    prodFilms.fold(Seq(
      s"no per-film production export beside this corpus (${ProdFilms.pathFor(corpusKey)}) — it was recorded before the " +
        "recorder wrote one, so the band can name no films; the next recording carries it")) { prod =>
      // as the projection serves them: each take a hand judgement calls wrong withdrawn
      val decisions = w.identityModel.current(5.minutes).map(model => TakeJudgements.withdraw(model.resolution, w.judged).decisionOf)
      val diff      = FilmCoverageDiff.ofReplay(screening, prod, decisions)
      val name      = s"$corpusKey-coverage"
      val report    = ConvergenceDiagnostics.write(name, diff.full)
      val heading = s"coverage against production, film by film — every film in $report (the job's convergence-diagnostics artifact):"
      val lines = heading +: (diff.summary ++
        decisions.fold(Seq("the identity model could not be read, so no film's decision is shown"))(_ => Nil) ++
        (if failing.isEmpty then Nil
         else s"the films behind ${failing.toSeq.sorted.mkString(", ")}, largest cause first:" +: diff.details(failing, GapFilmsShown)))
      ConvergenceDiagnostics.summarise(name, s"${country.displayName}: coverage against production, film by film", lines)
      lines
    }

  /** Every cinema, showtime and film the DATABASE holds, versus what the web
   *  would actually render.
   *
   *  The two specs above are both blind to loss: a pipeline that dropped half the
   *  corpus on the floor would still settle to a fixpoint, and would still do so
   *  identically whatever order it read things in. Convergence says the corpus
   *  stops changing; it says nothing about the corpus being COMPLETE. This is the
   *  one that would have caught a projection that quietly served fewer films than
   *  it was given.
   *
   *  The expectation is read back out of `cinema_scrapes` rather than from the
   *  generator, so what is being compared is what the database actually holds
   *  against what the read model actually emits — the whole path, end to end.
   *
   *  Subset, not equality, in both directions that matter: the read model may
   *  legitimately hold MORE (a folded film carries several venues' spellings into
   *  one row) but never less. */
  /** What the corpus LEFT BEHIND. The other legs all ask what the pipeline emits; this one
   *  asks what it stranded, which is invisible to every one of them because a stranded row is
   *  by definition attached to nothing.
   *
   *  Both checks are here because both were real, and neither had a test:
   *
   *  - ORPHANED SIDE ROWS. `movie_slots` and `screenings` are keyed by film id and are meant
   *    to be emptied by `MovieRepository.delete`/`deleteById` when their film leaves. The
   *    old pipeline's staging fold (since deleted) bypassed that with a direct `deleteOne`,
   *    so a retired key's cinemas stayed behind; prod carried 767 such rows across 90 films
   *    until they were reaped on 2026-08-06. A retirement must MIGRATE them onto the film
   *    that takes them, and this is what keeps that true. Deleting them is not the fix —
   *    @8033e39c6 tried it and took prod PL from 39,413 upcoming showtimes to 18,161, because
   *    most retirements are re-keys and the loser's rows are the film's only copy until the
   *    winner is written.
   *
   *  - KEY DRIFT against the persisted `_id`. A row's `_id` is `sanitize(title)|year`, and
   *    every reader re-derives the title from the record (`StoredMovieDto.fromStorage`).
   *    When the derived title re-sanitizes to a different prefix the two disagree, and that
   *    gap is load-bearing twice over: `MovieCache.rehydrate` files the row under the derived
   *    key and migrates it, deleting the old `_id`, while `MixedFilmSplitter` looks the row up
   *    by the derived id and gets a clean "not found" for a film that is right there. Both
   *    are how a film silently loses its board. */
  /**
   * The SUSPECT-TAKE ratchet ([[tools.SuspectTakesAudit]]) over every take of the settled corpus — the whole corpus, not
   * only the unmatched clusters `UnmatchedClustersRatchetSpec` replays: a take a signal suspects ([[services.identity.agreement.SuspectTakes]]:
   * a title covering a fragment of the billing, a film far older than its screening, a runtime or instalment the listing
   * contradicts, a feed's own TMDB id against it, a fill rule alone) is judged in `identity-judgements.tsv` or tolerated
   * there in scope `served` (an undecided suspect standing since the ratchet was armed, which only shrinks, or a known-wrong
   * take); and no take is one a judgement calls wrong but those. Every
   * suspect, with its reasons, goes to the leg's diagnostics; the unjudged ones to the run's summary page and to
   * `<corpusKey>-suspect-unjudged.txt`.
   *
   * REPORTED, NEVER FAILED: whole-corpus, this judges the recording as much as the code, and a suspect a new recording
   * brought turned every push red (10-13/14). What the CODE made is judged by the identity takes check instead
   * (`scripts/ci/identity_takes_diff.py`: the same recording resolved at the base and the head, a suspect new or moved at
   * the head fails), and the newest recording's unjudged ones are the Identity findings report's
   * (`.github/workflows/identity-findings-report.yml`: one issue per country, red past three days untriaged).
   */
  s"the ${country.displayName} identity takes" should "report every suspect take the judgements have not judged, and every one they call wrong" in {
    // the whole corpus's takes are what the labels and the baseline judge: a sample's slice resolves its clusters without
    // the neighbours that decide them, so its takes are no corpus's
    if corpusKey.endsWith("-sample") then cancel(s"$corpusKey is a sample: the full leg judges the whole corpus's takes")
    val (w, _)   = shared
    val tick     = w.projectIdentity()
    val decided  = tick.resolution.getOrElse(fail(s"the projection after the settle was refused: ${tick.refused.getOrElse("")}"))
    val model    = w.identityModel.current(5.minutes).getOrElse(fail("the identity model could not be read"))
    val lookups  = w.storedLookups()
    val (corpus, reading) = tools.ThreadAllocation.of(services.identity.agreement.SuspectTakes.corpus(decided, model.listings, lookups,
      id => lookups.film(id).answered.flatten))
    val year     = java.time.LocalDate.ofInstant(clock.instant(), CorpusCoverage.zoneOf(country)).getYear
    val judged   = tools.IdentityJudgements.read()
    val labels   = tools.IdentityJudgements.labels(judged)
    val (verdict, judging) = tools.ThreadAllocation.of(tools.SuspectTakesAudit.judge(country.code, corpus, year, labels,
      tools.IdentityJudgements.tolerated(judged, tools.IdentityJudgements.Scope.Served).keySet))
    // what the worker's count costs, on its own thread, per written projection of the whole corpus (`SuspectTakeCount`): held, nothing
    val counted = tools.Stopwatch.start()
    val (_, counting) = tools.ThreadAllocation.of(new services.identityprojection.SuspectTakeCount(lookups,
      services.identityprojection.PrefetchedRecords.of(w.storedLookups()), clock, CorpusCoverage.zoneOf(country), _ => (), _.run(), () => false)(
      decided, model.listings))
    info(f"${country.displayName}: the worker's suspect-take count took ${counted.seconds}%.1fs and allocated ${counting / 1000000} MB")
    info(s"${country.displayName}: ${corpus.takes.size} listings' takes, ${verdict.suspects.size} suspect billing(s), ${verdict.fresh.size} unjudged; " +
      s"${tools.SuspectTakesAudit.byCount(verdict.suspects)}; allocated ${reading / 1000000} MB reading the takes, ${judging / 1000000} MB judging them" +
      (if verdict.gone.isEmpty then "" else s"; ${verdict.gone.size} served tolerance(s) no longer suspect — strike them"))
    val name = s"$corpusKey-suspect-takes"
    val report = ConvergenceDiagnostics.write(name, verdict.suspects.map(_.line) ++ verdict.gone.map(g => s"GONE\t${g.productIterator.mkString("\t")}"))
    // the takes themselves, for tuning a signal on what this leg judged (`scripts.SuspectTakesMeasure --dumps`)
    tools.UnmatchedClusters.write(ConvergenceDiagnostics.Directory.resolve(s"$corpusKey-takes").resolve(s"${country.code}.json.gz"),
      tools.SuspectTakesAudit.capture(country, corpus, decided.decisions, model.listings))
    val unjudged = verdict.fresh.map(_.render) ++ verdict.wrong.map(t => s"WRONG by identity-judgements.tsv: ${t.listing.venue}\t${t.listing.rawTitle}\t${t.film} ${t.record.title}")
    // what the Identity findings report reads: `suspect|wrong|catalogue <TAB> venues <TAB> rawTitle <TAB> film <TAB> title <TAB> reasons`
    val unjudgedLines =
      verdict.fresh.map(s => Seq("suspect", s.venues.mkString(", "), s.rawTitle, s.film, s.title, s.reasons.map(_.render).distinct.mkString("; "))) ++
        verdict.wrong.map(t => Seq("wrong", t.listing.venue, t.listing.rawTitle, t.film,
          s"${t.record.title} (${t.record.year.fold("?")(_.toString)})", tools.SuspectTakesAudit.WrongReason)) ++
        // one catalogue id whose listings were taken as two films: a row per side and billing, the report's to judge
        services.identity.agreement.CatalogueSplits.of(corpus.takes).flatMap(split => split.takes.groupBy(_.listing.rawTitle).toSeq.sortBy(_._1).map {
          case (raw, ts) => Seq("catalogue", ts.map(_.listing.venue).distinct.sorted.mkString(", "), raw, split.film, split.title, split.why)
        })
    ConvergenceDiagnostics.write(s"$corpusKey-suspect-unjudged", unjudgedLines.map(_.map(tools.UnmatchedClusters.singleSpaced).mkString("\t")))
    if unjudged.nonEmpty then
      ConvergenceDiagnostics.summarise(name, s"${country.displayName}: suspect takes to judge into identity-judgements.tsv -- reported, the " +
        s"recording's as much as the code's (all in $report; the code's are the identity takes check's)", unjudged)
    withClue("the settled projection took no listing, so there was nothing to judge: ")(corpus.takes should not be empty)
  }

  s"the ${country.displayName} corpus" should "strand no side rows and no drifted keys" in {
    {
      val (w, _) = shared
      val normalizer = w.movieCache.normalizer
      val rows       = w.movieRepository.findAll()
      val live       = rows.map(r => r.id).toSet
      val slotRows   = w.slotsRepository.findAll()
      val screenRows = w.screeningsRepository.findAll()

      // Anti-vacuity: a corpus with no side rows would pass both checks by holding nothing.
      withClue("the leg produced no films, so this asserts nothing: ")(live should not be empty)
      withClue("nothing reached `movie_slots`, so the orphan check below is vacuous — the " +
               "storage split is what puts cinemas there, and without it this leg is not " +
               "exercising production's shape at all: ")(slotRows should not be empty)

      val slotOrphans   = (slotRows.keySet -- live).toList.sorted
      val screenOrphans = (screenRows.keySet -- live).toList.sorted
      info(s"${country.displayName}: ${live.size} film(s), ${slotRows.size} slot row(s), " +
           s"${screenRows.size} screening row(s)")

      withClue(s"${slotOrphans.size} film(s) hold `movie_slots` rows with no `movies` row: " +
               s"${slotOrphans.take(8).mkString(", ")}\n") {
        slotOrphans shouldBe empty
      }
      withClue(s"${screenOrphans.size} film(s) hold `screenings` rows with no `movies` row — " +
               s"those showtimes are attached to nothing and no reader can reach them: " +
               s"${screenOrphans.take(8).mkString(", ")}\n") {
        screenOrphans shouldBe empty
      }

      // One document per key. Ids are permanent and opaque now (`FilmId`), so a row whose
      // display title drifted is simply retitled on its next write; what must never happen
      // is two documents answering to one key — the hydrate would union them into one
      // cache entry and reconcile the pair every boot.
      val duplicated = ServedCorpusInvariants.duplicatedKeys(rows, normalizer)
      withClue(s"${duplicated.size} key(s) are stored as several `movies` documents: " +
               s"${duplicated.take(8).mkString("; ")}\n") {
        duplicated shouldBe empty
      }
    }
  }

  /** A served-corpus check's findings judged against what the RECORDING'S OWN SUITE found over the same corpus
   *  ([[tools.ServedFindings]]): the report of those the code added, to fail on. Those the recording's suite found too
   *  are the data's -- told here and in the leg's summary, triaged from the Identity findings report, never failed.
   *  With no base laid (every gate leg, a recording's own suite) every finding fails, as it always did. */
  private def failingOf(check: String, findings: Seq[ServedFinding]): Seq[String] = {
    val verdict = ServedFindings.judged(corpusKey, check, harness.corpusRunId.map(_.value), findings)
    if verdict.standing.nonEmpty then
      info(s"${country.displayName} $check: ${verdict.standing.size} finding(s) the recording's own suite found too -- the " +
           s"data's, not failed:\n${ServedFindings.report(verdict.standing).mkString("\n")}")
    ServedFindings.report(verdict.failing)
  }

  s"the ${country.displayName} read model" should
    "emit every cinema, showtime and film the archive holds" in {
    {
      val (w, archive) = shared

      // ── what the DATABASE holds ──────────────────────────────────────────────
      val stored          = archive.findAll()
      val storedCinemas   = stored.filter(_.films.nonEmpty).map(_.cinema.displayName).toSet
      val storedScreenings = stored.flatMap(row =>
        row.films.flatMap(_.showtimes.map(st => (row.cinema.displayName, st.dateTime)))).toSet
      val storedTitles    = stored.flatMap(_.films.map(_.movie.title)).toSet

      // ── what the WEB would render ────────────────────────────────────────────
      val rows = country.cities.sortBy(_.slug).flatMap(c =>
        new MovieControllerService(w.webReadModel, w.clock).toSchedules(c, renderAt))
      val shown        = rows.flatMap(_.showings.flatMap(_._2))
      val shownCinemas = shown.map(_.cinema.displayName).toSet
      val shownScreenings = shown.flatMap(cs => cs.showtimes.map(st => (cs.cinema.displayName, st.dateTime))).toSet
      val shownTitles  = rows.map(_.movie.title).toSet

      info(s"${country.displayName}: archive holds ${storedCinemas.size} cinemas / " +
           s"${storedScreenings.size} distinct screenings / ${storedTitles.size} scraped titles; " +
           s"read model emits ${shownCinemas.size} cinemas / ${shownScreenings.size} screenings / ${shownTitles.size} films")
      storedCinemas should not be empty

      val lostCinemas = storedCinemas -- shownCinemas
      val lostScreenings = storedScreenings -- shownScreenings

      // A scraped title need not survive VERBATIM — folding is the point, and
      // "Diuna (dubbing)" is meant to come out as "Diuna". What must survive is
      // the FILM: every title the archive holds has to be represented by some
      // emitted film that it folded into, so nothing vanishes without a home.
      // Compared on the canonical key, not the spelling: the projection derives a
      // film's DISPLAY title, so a corpus row stored as "Cicha garden ii" is
      // legitimately emitted as "Cicha Garden II". Matching raw strings reported
      // six such films as lost when every one of them was on the page.
      val settled  = w.movieCache.snapshot().map(r => w.movieCache.normalizer.sanitize(r.title)).toSet
      val emitted  = shownTitles.map(w.movieCache.normalizer.sanitize)
      val homeless = settled -- emitted
      def named(what: String, offenders: Iterable[String]) = offenders.toSeq.map(o => ServedFinding(what, o, o))
      val failing = failingOf("emit",
        named("cinema(s) in cinema_scrapes never reach the read model", lostCinemas) ++
        named("stored screening(s) never reach the read model", lostScreenings.toSeq.sorted.map { case (c, at) => s"$c at $at" }) ++
        named("settled film(s) exist in the corpus but are emitted by nothing", homeless))
      withClue(s"${country.displayName}'s read model does not emit what its archive holds:\n${failing.mkString("\n")}\n") {
        failing shouldBe empty
      }
    }
  }

  /** The no-loss claim above, per LISTING rather than per set — see [[ServedCorpusInvariants]]
   *  for the mistakes a set of `(cinema, start)` pairs cannot see (a listing folded onto the
   *  wrong film, one film's copy of a shared start time dropped, a showtime served twice). */
  s"the ${country.displayName} read model" should
    "serve every archived listing under the one film that holds it, and nothing else" in {
    {
      val (w, archive) = shared
      val stored     = archive.findAll()
      val served     = w.readModelRepository.findAllMovies()
      val screenings = w.readModelRepository.findAllScreenings()
      info(s"${country.displayName}: ${ServedCorpusInvariants.listings(stored).size} archived listing(s) with showtimes " +
           s"against ${served.size} served card(s) and ${screenings.size} screening row(s)")
      // Anti-vacuity: an empty side makes every per-listing check below hold by holding nothing.
      withClue("nothing to follow — no archived listing carries a showtime, or the read model serves nothing: ") {
        ServedCorpusInvariants.listings(stored) should not be empty
        screenings should not be empty
      }
      val records  = w.movieRepository.findAll()
      val known    = ConvergenceKnownIssues.WrongMerges.getOrElse(country.code, Set.empty)
      val problems = failingOf("served", ServedCorpusInvariants.findings(ServedCorpusInvariants.listings(stored),
        records, served, screenings, w.movieCache.normalizer, country = Some(country), knownWrongMerges = known))
      // A known wrong merge whose film this corpus holds must still be found, or its entry
      // is stale and would hide the next one.
      val present  = records.map(_.key(w.movieCache.normalizer)).toSet
      val stale    = (known intersect present) -- ServedCorpusInvariants.wrongMerges(records, w.movieCache.normalizer).map(_._1)
      withClue(s"${stale.mkString(", ")} no longer merge(s) wrongly — delete the entry from " +
               "ConvergenceKnownIssues.WrongMerges so it cannot hide the next one: ") {
        stale shouldBe empty
      }
      withClue(s"${country.displayName}'s served corpus does not match its archive:\n${problems.mkString("\n")}\n") {
        problems shouldBe empty
      }
    }
  }

  /** Every card the settled corpus serves is one a user can trust — see [[ServedOutputInvariants]]:
   *  one card per film and slug in a city, no showtime listed twice, every link followable, every
   *  rating in range and linked to its own film, the year TMDB's, the title free of screening markers,
   *  country and genre names the country's language spells. The same rules the Polish fixture boot is
   *  held to (`ServedOutputInvariantsSpec`), over this country's recorded corpus. */
  s"the ${country.displayName} read model" should "serve only cards that keep the served-output invariants" in {
    {
      val (w, _) = shared
      val cards = ServedOutputInvariants.cardsOf(w, country, w.movieCache.normalizer, renderAt)
      info(s"${country.displayName}: ${ServedOutputInvariants.coverage(cards)} held to the served-output invariants")
      withClue("the read model serves no card, so this asserts nothing: ")(cards should not be empty)
      // A recorded corpus moves nightly: what it finds is REPORTED — here and in the leg's step summary —
      // never failed, so a recording cannot turn the lane red under an unrelated push.
      val enforced = ServedOutputAllowlist.judge(country, w.movieCache.normalizer, cards).enforced(ServedOutputAllowlist.CorpusKind.Recorded)
      if enforced.reported.nonEmpty then {
        val report = s"${country.displayName}: ${enforced.reported.size} served-output finding(s) over the recorded corpus — fix the " +
          s"stage that produced the value, or allowlist the card in ServedOutputAllowlist with why:\n${enforced.reported.mkString("\n")}"
        info(report)
        appendToStepSummary(s"```\n$report\n```")
      }
      enforced.failures shouldBe empty
    }
  }

  /**
   * The NEXT DAY, over the settled corpus: every venue re-reports its listing with the
   * first day's showtimes gone, a few films open at one more venue in their city, one venue
   * fails outright and one comes back empty.
   *
   * Every claim above replays IDENTICAL input, and identical input cannot tell a pipeline
   * that re-scrapes idempotently from one that has stopped taking re-scrapes at all: both
   * write nothing. This is the one tick whose input moves, so it is the one that sees a
   * landing that ignores a known venue, showtimes that are never removed, a film that
   * stays served after its last listing left, a known film that fails to fold onto its row
   * at a new venue, and — the other direction — a venue whose scrape FAILED being read as
   * a venue that stopped showing everything, which is how a film vanishes from a city
   * because one site was down for a tick.
   *
   * DECLARED LAST, and it has to be: it moves the shared corpus on by a day, and every
   * test before it asserts the first day.
   */
  s"the ${country.displayName} pipeline" should
    "take the next day's listings — films leave, films gain venues, a failed venue keeps its own — and move nothing else" taggedAs NextDay in {
    {
      val (w, _) = shared
      val normalizer = w.movieCache.normalizer
      val today      = w.archivedListings
      // The day after the corpus's TYPICAL first day — the median venue's earliest showtime
      // — not after its earliest showtime of all, which is some white venue's weeks-old last
      // scrape and would move nothing anywhere else.
      val firstDays  = today.values.flatMap(_.flatMap(_.showtimes).map(_.dateTime.toLocalDate).minOption).toSeq.sorted
      val cutoff     = firstDays(firstDays.size / 2).plusDays(1).atStartOfDay
      def fromCutoff(cm: CinemaMovie) = NextDayListings.fromCutoff(cm, cutoff)
      val tomorrow   = NextDayListings.of(today, cutoff)

      // The two failing venues: the first two, by name, with two or more films still
      // screening tomorrow — so each has something to lose.
      val failing  = tomorrow.toSeq.filter(_._2.sizeIs >= 2).map(_._1).sortBy(_.displayName).take(2)
      val throwing = failing.headOption.toSet
      val blank    = failing.drop(1).toSet

      // Arrivals: up to three RESOLVED films open at a further venue in the same city — the
      // multi-venue landing, which must fold onto the known row rather than divert a
      // newcomer. The copy drops the source venue's film link: a link into another venue's
      // site is not something a real listing carries.
      val before     = w.movieRepository.findAll()
      val holderOf: Map[(Cinema, String), StoredMovieRecord] = before.flatMap(r =>
        r.record.data.keysIterator.collect { case models.CinemaShowing(c, key) => (c, key) -> r }).toMap
      // Each (venue, title)'s slot key once: the checks below ask it of every venue's films once per
      // slot they test — millions of title cleanings over the US corpus, for ~100,000 answers.
      val slotKeys = mutable.HashMap.empty[(Cinema, String), String]
      def keyOf(c: Cinema, cm: CinemaMovie) = slotKeys.getOrElseUpdate((c, cm.movie.title), ScrapeListing.slotKey(c, cm.movie.title, normalizer))
      val receivers  = tomorrow.toSeq.filter { case (c, fs) => fs.nonEmpty && !failing.contains(c) }.sortBy(_._1.displayName)
      val arrivals: Seq[(Cinema, CinemaMovie, StoredMovieRecord)] =
        tomorrow.toSeq.sortBy(_._1.displayName).iterator.flatMap { case (from, fs) =>
          // A listing with showtimes: one billed with none (kept as billed) opens nowhere new.
          fs.filter(_.showtimes.nonEmpty).sortBy(_.movie.title).iterator.flatMap { cm =>
            holderOf.get((from, keyOf(from, cm))).filter(_.record.tmdbId.isDefined).flatMap { film =>
              receivers.find { case (to, listed) =>
                to != from && Cinema.cityOf(to) == Cinema.cityOf(from) &&
                  !film.record.data.keysIterator.exists(models.Source.cinemaOf(_).contains(to)) &&
                  !listed.exists(l => keyOf(to, l) == keyOf(to, cm))
              }.map { case (to, _) => (to, cm.copy(cinema = to, filmUrl = None), film) }
            }
          }
        }.distinctBy(_._3.id).take(3).toSeq
      // Withdrawals: up to three films shown at ONE venue only end their run there while the
      // venue keeps its board — the film leaves the country, and the slot must go with it
      // rather than keep serving the showtimes it had. Only from venues where one title less
      // is not a degraded scrape by production's own breadth rule, or the guard would keep
      // the slot on purpose.
      val listingsOf = before.map(r => r.id -> r.record.data.keysIterator.count(models.Source.cinemaOf(_).isDefined)).toMap
      val withdrawn: Seq[(Cinema, CinemaMovie, StoredMovieRecord)] =
        // At least one title must remain: an EMPTY listing is the empty-scrape guard's case (the
        // venue keeps everything), which the blank venue below already covers.
        receivers.iterator.filter { case (c, fs) => fs.sizeIs >= 2 && !arrivals.exists(_._1 == c) }.flatMap { case (c, fs) =>
          // Both scrape guards, asked as production asks them — against what the venue HOLDS
          // (today's board, its still-upcoming showtimes): a withdrawal either guard reads
          // as a degraded scrape keeps its slot on purpose, and proves nothing here.
          val held = fs.map(_.showtimes.size).sum
          def healthyWithout(cm: CinemaMovie): Boolean =
            !ScrapeHealth.looksPartial(today.getOrElse(c, Nil).size, fs.size - 1) &&
              ScrapeHealth.depth(held, held - cm.showtimes.size, consecutiveRejections = 0) == ScrapeHealth.Depth.Healthy
          fs.filter(_.showtimes.nonEmpty).sortBy(_.movie.title).iterator.filter(healthyWithout).flatMap(cm =>
            holderOf.get((c, keyOf(c, cm)))
              .filter(r => listingsOf.get(r.id).contains(1) && !arrivals.exists(_._3.id == r.id))
              .map(r => (c, cm, r))).take(1)
        }.take(3).toSeq
      val reported: Map[Cinema, Seq[CinemaMovie]] =
        tomorrow.map { case (c, fs) =>
          c -> (fs.filterNot(cm => withdrawn.exists(w => w._1 == c && w._2 == cm)) ++ arrivals.collect { case (`c`, cm, _) => cm })
        }

      // What the served corpus must match afterwards: each venue's new listing, except that
      // a venue which failed or came back empty keeps the one it had.
      val expected: Seq[(Cinema, CinemaMovie)] = today.toSeq.flatMap { case (c, fs) =>
        (if failing.contains(c) then fs.map(fromCutoff) else reported.getOrElse(c, Nil)).map(c -> _)
      }

      // The films whose every listing is word-for-word what they had — no showtime of theirs
      // fell before the cutoff, none of their venues failed, no venue gained them. A tick
      // that rewrites one of THEM is churn, whatever else it had to do.
      val touchedVenues = failing.toSet ++ arrivals.map(_._1) ++ withdrawn.map(_._1)
      val ownUnchanged = before.filter { r =>
        !arrivals.exists(_._3.id == r.id) &&
          r.record.data.keysIterator.forall {
            case models.CinemaShowing(c, key) =>
              !touchedVenues.contains(c) &&
                today.getOrElse(c, Nil).filter(cm => keyOf(c, cm) == key).forall(cm => fromCutoff(cm) == cm)
            case _ => true
          }
      }
      // A cut-over country's films are decided a FAMILY at a time — the listings whose candidates
      // compete — so a film is untouched only when no listing in its family changed: a sibling
      // that leaves can settle what it had kept open. Run 36777365475: 'DKF Zamek: Lawa' (Wajda,
      // 1989) ending let a bare 'Lawa' join 'Konwicki. Lawa' (2023), its own listing unchanged.
      val familyOf: Map[models.ListingKey, Int] =
        w.identityModel.familyOf(scala.concurrent.duration.Duration(5, "minutes"))
          .getOrElse(fail("the identity model could not be read for the next day's families"))
      def familiesOf(r: StoredMovieRecord): Set[Int] =
        r.record.data.toSeq.flatMap { case (source, slot) => models.ListingKey.ofSource(source, slot) }.flatMap(familyOf.get).toSet
      // By id, not `ownUnchanged.contains`: that compared every record against every other —
      // quadratic in the corpus, on a US-sized one.
      val ownUnchangedIds = ownUnchanged.iterator.map(_.id).toSet
      val movedFamilies = before.filterNot(r => ownUnchangedIds(r.id)).flatMap(familiesOf).toSet
      val unchanged     = ownUnchanged.filter(r => (familiesOf(r) & movedFamilies).isEmpty)
      // ...nor when what its family LEARNED from the corpus around it moved: a piece of its title recurring across
      // fewer titles, a banner's house. The model wakes a family on exactly that ([[IncrementalResolver.contextSliceOf]]),
      // and a sibling billed under its banner that leaves is a new day's fact like a family member that leaves. Run
      // 47597446111: three of Kino Wisła's five "24. Festiwal TERRA - …" titles ended on day one, the banner no longer
      // recurred, and the untouched "NOWA ZELANDIA - W POSZUKIWANIU KIWI" lost the film its title named only by a tag.
      def listingKeysOf(r: StoredMovieRecord) = r.record.data.toSeq.flatMap { case (source, slot) => models.ListingKey.ofSource(source, slot) }
      def learnedAround(records: Seq[StoredMovieRecord]) =
        w.identityModel.caughtUp(5.minutes)(engine => records.map(r => r.id -> listingKeysOf(r).map(key =>
          engine.contextSliceOf(key).map(s => (s.wholeTitles, s.bannerSegments, s.recurringSegments, s.repeatedSegments, s.houses)))).toMap)
          .getOrElse(fail("the identity model could not be read for what the next day's families learned"))
      val learnedOnDayOne = learnedAround(unchanged)
      val leaving = before.filter(r => r.record.data.keysIterator.forall {
        case models.CinemaShowing(c, key) => !failing.contains(c) && !reported.getOrElse(c, Nil).exists(cm => keyOf(c, cm) == key)
        case _                            => true
      })
      info(s"${country.displayName}: next day from $cutoff — ${leaving.size} film(s) leave, ${arrivals.size} gain a venue " +
           s"(${arrivals.map { case (to, cm, _) => s"'${cm.movie.title}' at ${to.displayName}" }.mkString(", ")}), " +
           s"${withdrawn.size} withdrawn (${withdrawn.map { case (c, cm, _) => s"'${cm.movie.title}' at ${c.displayName}" }.mkString(", ")}), " +
           s"${throwing.map(_.displayName).mkString} throws, ${blank.map(_.displayName).mkString} comes back empty, " +
           s"${unchanged.size} film(s) untouched" +
           s" (${ownUnchanged.size - unchanged.size} more share a family with a changed listing)")
      withClue("the next day moves nothing, so it would prove nothing — the corpus has no second day or no venue to fail: ") {
        arrivals should not be empty
        withdrawn should not be empty
        failing should have size 2
        unchanged should not be empty
      }

      // A CITY RENAME deployed overnight: every row already projected for a city that has a
      // former slug is filed under that former slug, exactly as the rename leaves them
      // (`CityScreening._id` is `film|city|cinema`). The city must keep serving every film
      // it served (the read side falls back to the former bucket), and the next day's
      // projection must leave nothing behind under the old name — the cross-country check
      // below reports any row outside the country's CURRENT cities.
      val service  = new MovieControllerService(w.webReadModel, w.clock)
      val renamed  = country.cities.filter(c => country.formerSlugs(c.slug).nonEmpty).sortBy(_.slug)
      def filmsIn(c: City) = service.toSchedules(c, renderAt).map(_.resolved._id).toSet
      val servedBefore = renamed.map(c => c -> filmsIn(c)).toMap
      // The read model read ONCE, the moves worked out in memory and written as their net effect:
      // one bulk upsert and the deletes, where row by row it was two round trips a row
      // (CityRenameRefile).
      val renamedRows = step("city rename") {
        if renamed.isEmpty then 0 else {
          val refile = CityRenameRefile.of(w.readModelRepository.findAllScreenings(),
            renamed.map(c => c.slug -> country.formerSlugs(c.slug).head))
          w.readModelRepository.upsertScreenings(refile.upserts)
          refile.deletes.foreach(w.readModelRepository.deleteScreening)
          refile.upserts.size
        }
      }
      // The rename reaches production as a DEPLOY: the next worker boots over rows it did not
      // write, and seeds its projector from them.
      if renamed.nonEmpty then services.readmodel.ReadModelBootSeed(w.readModelProjector).fromReadModel()
      w.webReadModel.reload()
      val renameLost = renamed.flatMap { c =>
        val lost = servedBefore(c) -- filmsIn(c)
        Option.when(lost.nonEmpty)(s"${c.slug} (renamed from ${country.formerSlugs(c.slug).mkString(", ")}) stopped serving " +
          s"${lost.size} of ${servedBefore(c).size} film(s) the moment the rename deployed: " +
          lost.toSeq.sorted.take(6).map(id => w.webReadModel.movie(id).fold(id.value)(m => s"'${m.title}' ($id)")).mkString(", "))
      }
      info(s"${country.displayName}: city rename — ${if renamed.isEmpty then "no city with a former slug" else
        renamed.map(c => s"${c.slug} ← ${country.formerSlugs(c.slug).head} (${servedBefore(c).size} film(s))").mkString(", ") +
          s"; $renamedRows screening row(s) refiled"}")

      // The model's decisions, read once a day: the day-one lag and awaits below read day one's, the denial crossings
      // after the next day compare both days', listing by listing.
      def decisionsNow() = w.identityModel.current(5.minutes).toSeq.flatMap(_.resolution.decisions)
      def byListing(decisions: Seq[services.identity.measures.ResolverDecision]) = decisions.flatMap(d => d.members.map(_.toString -> d)).toMap
      val dayOneDecisions = decisionsNow()
      // What each venue page an untouched film's day-one take still awaits left behind: stored, stamped, indexed, held
      // by a row -- so a take the next day settles names why the first day's rest did not.
      {
        val unchangedListings = unchanged.iterator.flatMap(r => r.record.data.toSeq.flatMap { case (s, d) => ListingKey.ofSource(s, d) }).toSet
        val enricherOf = w.detailEnrichers.groupBy(_.cinema.displayName)
        val heldRefs = w.movieCache.entries.iterator.flatMap(_._2.data.valuesIterator.flatMap(services.cinemas.common.DetailEnricher.nativeRefOf)).toSet
        val awaited = dayOneDecisions.filter(_.members.exists(unchangedListings)).flatMap(_.awaits).distinct
        // Whether a move the next day makes was already the day-one model's take (the corpus lagged it) or not (the
        // model's own state lagged a whole resolve): each unchanged listing whose stored film is not the model's.
        val modelTake = byListing(dayOneDecisions).map { case (listing, d) => listing -> (d.film, d.headline) }
        CorpusDiff.modelAhead(unchanged.flatMap(r => r.record.data.toSeq.flatMap { case (s, d) => ListingKey.ofSource(s, d) }
            .map(key => (r.title, key.toString, r.record.tmdbId))), modelTake)
          .foreach(line => println(s"[${country.code}] day-one lag: $line"))
        awaited.take(40).foreach {
          case question @ services.identity.vocabulary.Question.VenuePage(ListingKey.Native(venue, page, _)) =>
            enricherOf.getOrElse(venue, Nil).foreach { e =>
              def stamp(key: String) = w.freshnessStore.lastFetchedAt(key).fold("none")(_.toString)
              println(s"[${country.code}] day-one await: $question — stored ${w.venuePageStore.get(services.venuepages.VenuePageKey(e.detailGroup, page)).isDefined}" +
                s", indexed ${w.venuePageIndex.answer(e, page).isDefined}, asked ${stamp(services.venuepages.EnrichDetailsTasks.pageDedupKey(e.detailGroup, page))}" +
                s", attempted ${stamp(services.venuepages.EnrichDetailsTasks.pageAttempted(e.detailGroup, page))}, held by a row ${heldRefs(page)}, now ${clock.instant()}")
            }
          case question => println(s"[${country.code}] day-one await: $question")
        }
      }
      val dayOneEnds = dayOneAsks.mark()
      clock.advance(java.time.Duration.between(clock.instant(),
        cutoff.atZone(CorpusCoverage.zoneOf(country)).toInstant))
      step("nextDay") {
        val scrapers = w.cinemaScrapers.map(_.cinema).sortBy(_.displayName).map { c =>
          if throwing.contains(c) then new services.cinemas.common.CinemaScraper {
            val cinema: Cinema = c
            def fetch()(using ListingLedger): Seq[CinemaMovie] = throw new java.io.IOException(s"next day: ${c.displayName} is down")
            def scrapeHosts: Set[String] = Set.empty
          }
          else services.cinemas.common.PreScrapedCinemaScraper.replaying(c, if blank.contains(c) then Nil else reported.getOrElse(c, Nil))
        }
        // A venue that goes down is meant to: its failure is the case under test, not a gap. Both paths
        // land venues side by side, as production's scrape pool does: a cut-over intake into each venue's
        // own state, the pipeline into shared rows under the cache's per-title lock.
        step("  landing")(w.landCutover(scrapers)(_ => ()))
        // The day's films are decided by projecting what the intake now holds.
        settleOnce(w)
        // A DAY has passed, so the daily cleanup has run: a film whose last venue dropped it
        // holds no slot, and it is this sweep — not the tick — that deletes the row and so
        // retires its card. Without it the withdrawn films stay served as empty cards. Before
        // the re-try sweep, which would otherwise search for a row with no cinema left.
        w.unscreenedCleanup.removeUnscreened()
        step("  read model")(tools.WholeReconcile(w.readModelSweeper))
        w.readModelSweeper.pruneOrphans()
        FixpointPass.awaitStreamsQuiet(w)
      }

      val after    = w.movieRepository.findAll()
      val afterBy  = after.map(r => r.id -> r).toMap
      // The served-corpus checks against the recording's own suite's (`failingOf`); the rename and the churn below
      // stay strict: a film the next day rewrites is the re-ask gap a new day's data exposes, the check's whole point.
      val problems = failingOf("next-day", ServedCorpusInvariants.findings(expected, after, w.readModelRepository.findAllMovies(),
        w.readModelRepository.findAllScreenings(), normalizer, from = cutoff, country = Some(country),
        knownWrongMerges = ConvergenceKnownIssues.WrongMerges.getOrElse(country.code, Set.empty)))
      // A day passed, so the daily TMDB re-try asked again for every unmatched film and
      // re-dated its miss: the WHEN of a no-match moves, what it searched must not.
      def undated(r: StoredMovieRecord) = r.copy(record = r.record.copy(tmdbAttempt = r.record.tmdbAttempt.map(_.copy(at = Instant.EPOCH))))
      // ...and a chain's network-level detail slot (`CinemaNetworks`: one film's detail for every branch) a record
      // lacked on day one is the detail refresh coming due again, not churn: `ownUnchanged` exempts every non-venue
      // slot from "did its listings change", so its arrival cannot count as a rewrite either. Run 528 (#193): a
      // record vetoed off its TMDB film on day one carried no Cinema City slot, and day two's refresh wrote one.
      def lessArrivedNetwork(next: StoredMovieRecord, first: StoredMovieRecord) =
        next.copy(record = next.record.copy(data = next.record.data.filterNot { case (source, _) =>
          NextDayListings.isNetworkSlot(source) && !first.record.data.contains(source) }))
      val learnedMoved = { val now = learnedAround(unchanged); unchanged.filter(r => now.get(r.id) != learnedOnDayOne.get(r.id)) }
      info(s"${country.displayName}: ${learnedMoved.size} untouched film(s) whose family's learned corpus moved, not held to the churn check" +
        learnedMoved.sortBy(_.title).take(10).map(r => s"'${r.title}'").mkString(": ", ", ", ""))
      val learnedMovedIds = learnedMoved.iterator.map(_.id).toSet
      val rewritten = unchanged.filterNot(r => learnedMovedIds(r.id))
        .filterNot(r => afterBy.get(r.id).map(a => undated(lessArrivedNetwork(a, r))).contains(undated(r)))
      val churn = Option.when(rewritten.nonEmpty)(
        s"${rewritten.size} film(s) whose listings did not change were rewritten or lost:\n" +
          CorpusDiff.records(unchanged.sortBy(_.title), unchanged.flatMap(r => afterBy.get(r.id)).sortBy(_.title),
            "first day", "next day") +
          "\nwhat moved, and what day one should have re-asked:\n" +
          rewritten.sortBy(_.title).take(40).flatMap(r => afterBy.get(r.id).toSeq.flatMap(a =>
            NextDayReask.explain(r.record, a.record, dayOneAsks.dayOne(r.id, dayOneEnds)).map(line => s"  '${r.title}': $line")))
            .mkString("\n"))
      // Reported, never failed: a take that crossed a denial between the days -- a one-day wrong take the new day's corpus
      // cured, or a denial the new day lifted -- is named instead of hidden (docs/design/single-letter-search.md).
      val crossings = CorpusDiff.denialCrossings(byListing(dayOneDecisions), byListing(decisionsNow()))
      info(s"${country.displayName}: ${crossings.size} take(s) crossed a denial between the days" + crossings.take(40).mkString(":\n  ", "\n  ", ""))
      crossings.take(40).foreach(line => println(s"[${country.code}] denial crossing: $line"))
      val all = renameLost ++ problems ++ churn
      withClue(s"${country.displayName}'s next day did not land cleanly:\n${all.mkString("\n")}\n") {
        all shouldBe empty
      }
    }
  }
}

object CountryConvergenceBehaviour {
  /** The line a finished boot prints; `.github/actions/convergence-publish` greps for it. */
  val BootComplete = "boot complete"
}
