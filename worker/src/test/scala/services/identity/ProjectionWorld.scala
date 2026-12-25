package services.identity

import models.{CacheKey, StringPool, TmdbId}

import services.identityprojection.{IdentityProjection, IdentityProjectionMetrics}

import models.{Cinema, CinemaMovie, CinemaShowing, Country, MovieRecord, ScrapeAttempt}
import services.movies.{CaffeineMovieCache, CinemaSlotBuilder, ScreeningTokens, SingleCountryNormalizer, VenuePageFacts}
import services.scrapes.InMemoryScrapeGuardLedger
import services.scrapes.InMemoryScrapeArchiveRepository

import java.time.{Clock, LocalDateTime}
import services.identity.measures.Listing
import tools.SpecClock.given

/** A cut-over country's worker, as far as its identity projection goes: the real projection over the real cache, an
 *  in-memory store, intake and FilmId map. The resolver is the whole one over lookups that know no film (every
 *  cluster concluded unmatched) unless `resolve` says otherwise, and `details` answers the projection's TMDB fetches. */
private[identity] final class ProjectionWorld(
  val repository:    services.movies.MovieRepository & services.movies.MovieChangeFeed,
  venues:            Seq[Cinema],
  clock:             Clock,
  resolve:           (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = ProjectionWorld.unmatched,
  details:           (MovieRecord, TmdbId) => Option[MovieRecord] = (_, _) => None,
  listingsRead:      () => Unit = () => (),
  announceFails:     Boolean = false,
  val archive:       InMemoryScrapeArchiveRepository = new InMemoryScrapeArchiveRepository,
  val accepted:      InMemoryScrapeArchiveRepository = new InMemoryScrapeArchiveRepository,
  val filmIds:       InMemoryFilmIdCounterStore = new InMemoryFilmIdCounterStore,
  val fingerprints:  VenueSlotFingerprints = new InMemoryVenueSlotFingerprints,
  scopedBetweenWhole: Int = IdentityProjection.ScopedBetweenWhole,
  pages:             VenuePageFacts = VenuePageFacts.none,
  backlog:           () => Boolean = () => false,
  pagesMoved:        () => Option[Seq[(Cinema, String)]] = () => Some(Nil),
  slotMemoOf:        Long => VenueSlotMemo = new VenueSlotMemo(_),
  /** The identity history (`identity_history`): the takes each projection moved, kept across a restart. */
  val history:       services.tmdb.InMemoryIdentityHistory = new services.tmdb.InMemoryIdentityHistory,
  /** Whether a served take with no film is of a cluster not settled since this worker started (the agreement's
   *  [[agreement.AgreementStage.unsettledSinceBoot]]): its listings keep the film the store shows. */
  unsettledSinceBoot: services.identity.measures.ResolverDecision => Boolean = _ => false) {
  import ProjectionWorld.normalizer

  /** This world's worker restarted: what Mongo holds kept, everything in memory (the cache, the intake's held
   *  listings, the projection's slot memo and what it last read) built afresh. */
  def restarted: ProjectionWorld =
    new ProjectionWorld(repository, venues, clock, resolve, details, listingsRead, announceFails, archive, accepted, filmIds, fingerprints,
      scopedBetweenWhole, pages, backlog, pagesMoved, slotMemoOf, history, unsettledSinceBoot)

  val refusals   = scala.collection.mutable.ListBuffer.empty[IdentityProjectionMetrics.Refusal]
  val drifts     = scala.collection.mutable.ListBuffer.empty[Int]
  val reconciles = scala.collection.mutable.ListBuffer.empty[Boolean]
  /** Every listing whose TMDB film a written projection moved, in the order they were reported. */
  val takes      = scala.collection.mutable.ListBuffer.empty[TakeChange]
  /** Every reversal of a listing's last film change a written projection reported ([[TakeReversals]]). */
  val reversed   = scala.collection.mutable.ListBuffer.empty[TakeReversals.Reversal]
  /** Each count of suspect takes the projection asked for: how many decisions and listings it was handed. */
  val suspected  = scala.collection.mutable.ListBuffer.empty[(Int, Int)]
  /** What the last projection reported: its films. */
  var reported: Option[Int] = None
  /** Every enrichment the cache re-asked, by film title, in order: what a write changed that a lookup reads. */
  val retriggered = scala.collection.mutable.ListBuffer.empty[(String, Set[services.movies.RetriggerKind])]
  val cache      = new CaffeineMovieCache(repository, normalizer = normalizer, clock = _root_.tools.SpecClock.Pinned,
    retrigger = (key, _, kinds, _) => { retriggered += ((key.cleanTitle, kinds)); () }, stringPool = new _root_.models.StringPool).bootHydrated()
  val intake     = new IdentityListingIntake(accepted, archive, new services.identity.ScrapeLanding(accepted, archive, new InMemoryScrapeGuardLedger, normalizer, 3, services.movies.ListingIntakeMetrics.noop), normalizer, clock)
  val announced  = scala.collection.mutable.ListBuffer.empty[CacheKey]
  /** Every venue whose rows the projection read back, showtimes and all, to build its slots. */
  val rowsRead   = scala.collection.mutable.ListBuffer.empty[Cinema]
  private val metrics = new IdentityProjectionMetrics.Silent {
    override def projected(films: Int, listings: Int, regroupings: Regroupings, seconds: Double): Unit =
      reported = Some(films)
    override def refused(reason: IdentityProjectionMetrics.Refusal): Unit = { refusals += reason; () }
    override def drifted(films: Int): Unit = { drifts += films; () }
    override def reconciled(reconciliation: IdentityProjectionMetrics.Reconciliation): Unit = {
      reconciliation.measuredLabel.foreach(label => reconciles += label.toBoolean)
      ()
    }
    override def takesChanged(changes: Seq[TakeChange]): Unit = { takes ++= changes; () }
    override def takesReversed(reversals: Seq[TakeReversals.Reversal]): Unit = { reversed ++= reversals; () }
  }
  private val logger = play.api.Logger(classOf[IdentityProjection])
  private val slotBuilder = new CinemaSlotBuilder(Country.Poland.language, new StringPool)
  private val slotSource = new ArchiveSlotSources(normalizer, slotBuilder,
    ScreeningTokens.of(Country.Poland), venues => { rowsRead ++= venues; intake.rowsOf(venues) }, pages)
  private val drafter = new services.identityprojection.ProjectionDrafter(normalizer, slotSource, details,
    new services.identityprojection.RecordedSlotFingerprints(fingerprints, logger), slotMemoOf)
  val projection = new IdentityProjection(
    listings = () => { listingsRead(); intake.projectedByVenue(venues) },
    changedListings = () => { listingsRead(); intake.projectedChanged(venues) },
    resolve = resolve,
    cache = cache, filmIds = filmIds,
    scoping = new services.identityprojection.ProjectionScoping(normalizer, pagesMoved, unsettledSinceBoot),
    drafter = drafter,
    writer = new services.identityprojection.ProjectionWrite(cache, filmIds,
      (k, _) => { if (announceFails) throw new IllegalStateException(s"bus down for ${k.cleanTitle}"); announced += k; () },
      normalizer, drafter, backlog, logger),
    drift = new services.identityprojection.ProjectionDrift(normalizer, metrics, logger),
    // as the worker's: each take kept as the projection moves it (AsyncIdentityHistory writes takes before it returns),
    // the reversal count seeded from them at construction
    takeReports = new services.identityprojection.ProjectionTakeReports(metrics, (_, _) => (),
      new TakeChangeLines(Country.Poland, settings.CommitSha("0e41a4812")),
      new services.tmdb.TakeHistory(history, _ => Nil, "0e41a4812"),
      { val now = clock.millis(); new TakeReversals(seed = TakeReversals.Seed(services.tmdb.TakeHistory.reversalsHeld(history, now), now)) }, logger),
    metrics = metrics, clock = clock,
    scopedBetweenWhole = scopedBetweenWhole,
    suspects = (resolution, listings) => { suspected += ((resolution.decisions.size, listings.size)); () },
    // on the caller's thread: the specs read what a projection logs on their own thread (LogCapture.thisThread)
    runner = tools.DaemonExecutors.directExecutor())

  def scrape(listings: Map[Cinema, Seq[CinemaMovie]]): Unit = listings.foreach { case (c, fs) =>
    archive.record(ScrapeAttempt(c, Cinema.cityOf(c), clock.instant(), listingComplete = true, fs))
    intake.recordCinemaScrape(c, fs, listingIsComplete = true, sourceKey = None, viaFallback = false)
  }

  /** Every (venue, showtime) the stored films hold. */
  def showtimes: Set[(String, LocalDateTime)] = repository.findAll().flatMap(_.record.data.collect {
    case (CinemaShowing(c, _), sd) => sd.showtimes.map(s => c.displayName -> s.dateTime)
  }.flatten).toSet
}

private[identity] object ProjectionWorld {
  val normalizer: services.titles.TitleNormalizer = SingleCountryNormalizer.titleNormalizer

  /** A WHOLE resolve of the listings a projection reads, over lookups that know no film — the projection before the
   *  incremental model. */
  val unmatched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => {
    val listings = read()
    Some(IdentityProjection.Resolved(IdentityResolver.resolve(listings, NoFilmLookups, normalizer, ResolveInputs.of(new InMemoryPinStore().all())), listings.map(_.key).toSet))
  }

  /** The unmatched resolve with each cluster's decision replaced by what `decide` makes of it (`read` the listings the projection read). */
  def decidedBy(decide: (() => Seq[Listing], services.identity.measures.ResolverDecision) => services.identity.measures.ResolverDecision)
      : (() => Seq[Listing]) => Option[IdentityProjection.Resolved] =
    read => unmatched(read).map { r => r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map(decide(read, _)))) }

  /** Every cluster matched to a film numbered from 500 by its place, on its own match. */
  val numbered: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => unmatched(read).map { r =>
    r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.zipWithIndex.map { case (d, i) =>
      services.identity.measures.ResolverDecision(d.members, Some(TmdbId(500 + i)), 0.9, services.identity.measures.ResolverDecision.Basis.OwnMatch, Nil)() }))
  }
}
