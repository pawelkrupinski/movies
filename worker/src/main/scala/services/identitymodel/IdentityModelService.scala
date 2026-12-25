package services.identitymodel

import services.tmdb.{IdentityHistory, ListingHistoryEntries}
import java.util.concurrent.{ConcurrentHashMap, ExecutionException, RejectedExecutionException, ScheduledExecutorService, TimeUnit, TimeoutException}

import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import play.api.Logging
import services.identity.*
import services.identity.measures.{Listing, Resolution}
import services.identity.vocabulary.{AnswersChanged, CandidateQuery, ObservationReads}
import services.titles.TitleNormalizer

/** The model as a reader sees it: its resolution, what its lookups do not know yet, its listings. */
final case class ModelSnapshot(resolution: Resolution, gaps: AnswersChanged, listings: Seq[Listing],
                               questions: Seq[(Set[CandidateQuery], Boolean)] = Nil)

/** What the model did with one drained batch of events. */
final case class ModelBatch(venues: Int, observations: Int, familiesResolved: Int, families: Int, seconds: Double,
                            sizes: IncrementalResolver.FamilySizes, reads: BatchReads.Counts = BatchReads.Counts.None) {
  /** Whether it moved anything a projection reads: a venue's listings, or a family decided again. */
  def moved: Boolean = venues > 0 || familiesResolved > 0
}

/** The model's gauges; the Prometheus ones live in `services.metrics`. */
trait IdentityModelMetrics {
  def batch(batch: ModelBatch): Unit
  def rebuilt(): Unit
  /** A take-up (at boot, a retry, or a rebuild) failed: the model is down until one succeeds. */
  def takeUpFailed(): Unit
  /** The input gate holds `count` listings, the oldest waiting `oldestSeconds` (0 with none): after every drain and take-up. */
  def held(count: Int, oldestSeconds: Double): Unit = ()
  /** Held listings taken in, each after waiting so many seconds; `Boot`: by a take-up, its answers filed while down. */
  def promoted(heldSeconds: Seq[Double], phase: IdentityModelMetrics.Phase): Unit = ()
  /** Held listings taken in past the hold's bound, its questions still open: the backstop, never the rule. */
  def bounded(heldSeconds: Seq[Double]): Unit = ()
  /** After every drain and take-up: the listings billed (`present`), the departed ones the model holds as kept, and the
   *  departed ones the store holds as inputs ([[ListingRetention]]): the retention window's cost, watched before it bites. */
  def retention(present: Int, kept: Int, departed: Int): Unit = ()
  /** Departed listings deleted from the store as twins of a listing billed again under another key
   *  ([[ListingRetention.returnedUnderAnotherKey]]): `Boot` by a take-up, else by a drain. */
  def twinsDeleted(count: Int, phase: IdentityModelMetrics.Phase): Unit = ()
}
object IdentityModelMetrics {
  /** What moved a listing: a take-up at boot, or a drain. */
  enum Phase(val label: String) derives CanEqual { case Boot extends Phase("boot"); case Drain extends Phase("drain") }

  val Silent: IdentityModelMetrics = new IdentityModelMetrics {
    def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = ()
  }
}

/**
 * The identity model of one country, kept current by the pipeline's own events instead of a
 * whole-corpus resolve on a schedule (docs/design/identity-resolver.md §20):
 *
 *  - a venue's archived scrape ([[venueScraped]]) — its listings now, diffed against what the model
 *    holds there: a listing it no longer lists leaves the model, so a film nobody shows any more
 *    is swept by the event that stopped showing it;
 *  - new content filed under a key a question reads ([[observed]]: a TMDB store document, a venue
 *    page, a proposal) — mapped back through
 *    [[ObservationReads]] to the questions that read it.
 *
 * Events are queued from any thread and drained on ONE thread a moment after they arrive ([[wake]]: a burst together,
 * within `settle` of its first event — no period runs between events), as one
 * [[IncrementalResolver.batch]], so a family several venues touch in that window is resolved once.
 * On start it takes up the model its store kept ([[IncrementalResolver.restore]]) over the
 * archive's listings. A drain that fails leaves the engine half-updated, so the model is rebuilt
 * from its store rather than carried on. Readers on other threads ask the model's thread for a
 * snapshot ([[current]], [[peek]]), built only when asked.
 */
final class IdentityModelService(
  newModel:   () => IncrementalResolver,
  reads:      ObservationReads,
  archive:    () => Seq[Listing],
  normalizer: TitleNormalizer,
  settle:     FiniteDuration,
  scheduler:  ScheduledExecutorService,
  metrics:    IdentityModelMetrics = IdentityModelMetrics.Silent,
  /** Told of each batch the model drained: what moved, for whoever projects the model ([[EventTrigger]]). */
  batched:    ModelBatch => Unit = _ => (),
  // What the model's lookups report of their reading (`TrackedLookups.render`), for the take-up log.
  reading:    () => String = () => "",
  /** What the last batch or take-up read ([[BatchReads]], through `TrackedLookups.lastBatchReads`), for the gauges. */
  batchReads: () => BatchReads.Counts = () => BatchReads.Counts.None,
  /** Run on the model's thread before each drain: what turns queued announcements into observed keys
   *  (`VenuePageIndex.settle`), so the drain that follows takes them in. One that throws is logged, and
   *  the drain goes on: it must leave what it could not read for its next run. */
  beforeDrain: () => Unit = () => (),
  /** Which listings' venue pages are unread, each asked for as it is taken in or taken up (a cut-over country). */
  pageWait:   PageWait = PageWait.Never,
  /** Told each time the model is taken up — at boot, and a take-up retried after one failed: the first moment a
   *  projection of it can run (the boot's, which every projection on scrapes waits for). On the model's thread. */
  takenUp:    () => Unit = () => (),
  clock:      java.time.Clock,
  /** Where each listing the model takes in, re-published with another field or poster, or lets go is kept, before and
   *  after ([[HistoryEntry.Listing]]), by the build `build`: what a replay of a moment's takes resolves. */
  history:    IdentityHistory = IdentityHistory.Discard,
  build:      String = "",
  /** The kept listings' store, what a take-up reads them from when the store was never written, and how long a departed
   *  listing stays an input ([[ListingRetainer.Settings]]). */
  retained:   ListingRetainer.Settings = ListingRetainer.Settings.inMemory,
  /** The model's input gate (docs/design/identity-structural-fixes.md, fix 1): a listing's version is taken in only once
   *  every question its own facts put to the film databases' families is answered or given up on
   *  ([[ModelInputGate.Settings]]: the readiness, the held listings' store, the backstop). */
  gate:       ModelInputGate.Settings = ModelInputGate.Settings.inMemory,
  /** Whether a listing new to the model, its version held, is shown meanwhile on its own, Pending -- or not at all. */
  newWhilePending: IdentityModelService.NewWhilePending = IdentityModelService.NewWhilePending.Default
) extends Logging {

  private val venues       = new ConcurrentHashMap[String, Seq[Listing]]()
  /** Each changed key, at the latest position it changed at ([[ObservationReads.changed]]). */
  private val observations = new ConcurrentHashMap[String, java.lang.Long]()
  private var model: Option[IncrementalResolver] = scala.None
  /** The model's input gate (fix 1): the listings whose newest version is held on their own questions, read and moved on
   *  the model's thread. */
  private val inputGate = ModelInputGate.of(gate, metrics)

  /** A venue's scrape was archived: `listings`, its listings now, read as the take-up reads the archive's
   *  (`ModelRead.corpus`, the caller's: read whole, a venue scraped since boot fired rules a venue taken up lean never did
   *  — and the measurement, replaying recordings, could not tell which prod held). */
  def venueScraped(venue: String, listings: Seq[Listing]): Unit = { venues.put(venue, listings); wake() }

  /** New content was filed under `key` (the TMDB store, the venue page index): every question that read it before now
   *  is asked again, whoever filed it; one whose read began after it read it ([[ObservationReads.changedBy]]). A round's
   *  live asks file, then the round reads its gaps back (`StoredFirstLookups.fetch`), so a take-up over an empty store
   *  wakes none of its own questions by its filings (Germany sample, 2026-10-14: each woke its own, and the first drain
   *  resolved every family a second time). */
  def observed(key: String): Unit = { observations.merge(key, reads.changed(), (held, now) => math.max(held, now)); wake() }

  /** Drain soon: `quiet` after the last event of a burst, never more than `settle` after its first — so a burst several
   *  venues land in is resolved together, as the fixed `settle` period batched it, and an event alone is taken in within
   *  seconds. Nothing runs between events: there is no period, only the deadlines a drain leaves ([[drainAndReschedule]]).
   *  Called by every event this model queues, and by whoever files what a drain reads (`VenuePageIndex.pageRead`). */
  def wake(): Unit = scheduleWake(None, clock.millis())

  // The wake's due drain and burst start, moved together (a short, IO-free section: a deadline and a schedule call).
  private val wakeSerial = new tools.concurrent.SerialRunner
  private def waking[A](section: => A): A = wakeSerial.run(section)
  private var wakeDue: Option[(java.util.concurrent.ScheduledFuture[?], Long)] = scala.None
  private var burstSince = 0L
  /** A drain at the next event's debounce, or at `at` (a deadline) when that is sooner than any drain already due. */
  private def scheduleWake(at: Option[java.time.Instant], now: Long): Unit = waking(wakeAfter(at, now))

  /** Inside `waking`: the drain due for an event at `now` (or the deadline `at`), scheduled when sooner than any due
   *  ([[IdentityModelService.wakePlan]]). */
  private def wakeAfter(at: Option[java.time.Instant], now: Long): Unit = {
    val plan = IdentityModelService.wakePlan(at, now, wakeDue.map(_._2), burstSince, settle)
    burstSince = plan.burstSince
    if (plan.replace) {
      wakeDue.foreach(_._1.cancel(false))
      val run: Runnable = () => { waking { wakeDue = scala.None }; drainAndReschedule() }
      wakeDue = accepted(scheduler.schedule(run, math.max(0L, plan.due - now), TimeUnit.MILLISECONDS)).map(_ -> plan.due)
    }
  }

  /** The model brought up to NOW — taken up if it is not yet, every queued event drained — on its
   *  own thread: what a projection reads. `None` when it cannot be had within `timeout` (a rebuild
   *  still running) or the model could not be taken up. */
  def current(timeout: FiniteDuration): Option[ModelSnapshot] = onModel(timeout) {
    val now = clock.millis()
    // A take-up is tried here only if none was yet; one that failed is retried by [[tick]] alone, on its
    // backoff — never again at once, which held the model's thread for a second full take-up
    // (117–259 s on US) per refused projection, with nothing to drain meanwhile.
    if (firstTakeUpDue) tryTakeUp(now)
    catchUp(now)
    model.map(snapshotOf)
  }

  /** No take-up was tried yet, nor one failed and waits on its backoff. */
  private def firstTakeUpDue: Boolean = model.isEmpty && retryAt.isEmpty

  /** Each listing's family, the model brought up to now as [[current]] brings it — which a snapshot's resolution does
   *  not carry. `None` as [[current]]'s. */
  def familyOf(timeout: FiniteDuration): Option[Map[models.ListingKey, Int]] = onModel(timeout) {
    catchUp(clock.millis())
    model.map(_.familyOf)
  }

  /** `read` of the model caught up as [[peek]] catches it up -- never a take-up: what an operator's `TmdbFilmRefresh` reads
   *  its families from. `None` as [[peek]]'s. */
  def caughtUp[A](timeout: FiniteDuration)(read: IncrementalResolver => A): Option[A] = onModel(timeout) {
    catchUp(clock.millis())
    model.map(read)
  }

  /** The model caught up with what queued, if it has been taken up — never a take-up: what the
   *  fill reads, which must not wait on one. */
  def peek(timeout: FiniteDuration): Option[ModelSnapshot] = peek(timeout, clock.millis())

  /** [[peek]] caught up at `now`, the epoch millis its caller's unit of work read once. */
  def peek(timeout: FiniteDuration, now: Long): Option[ModelSnapshot] = onModel(timeout) {
    catchUp(now)
    model.map(snapshotOf)
  }

  // A snapshot is built only when read, on the model's thread — never per drain: on the US corpus
  // one is ~100k listings' worth of maps, and a drain runs every few seconds.
  private def snapshotOf(engine: IncrementalResolver) = ModelSnapshots.of(engine, newWhilePending.shown(inputGate.heldNew))

  // A request its reader gave up on is cancelled: one the model's thread has not reached yet never runs
  // (a take-up and a snapshot for nobody, delaying the next reader), one it is running finishes.
  private def onModel[A](timeout: FiniteDuration)(body: => Option[A]): Option[A] =
    accepted(scheduler.submit[Option[A]](() => body)).flatMap(answered(_, timeout))

  /** A request's answer within `timeout`; none for one that ran out of time (cancelled) or failed (logged at ERROR). */
  private def answered[A](request: java.util.concurrent.Future[Option[A]], timeout: FiniteDuration): Option[A] =
    try request.get(timeout.toMillis, TimeUnit.MILLISECONDS)
    catch {
      case _: TimeoutException => request.cancel(false); scala.None
      case failed: ExecutionException =>
        logger.error(s"identity model: a reader's request failed: ${failed.getCause}", failed.getCause); scala.None
    }

  /** A task the model's scheduler took; none once it is shut down (it refuses every task then). */
  private def accepted[A](submit: => A): Option[A] =
    try Some(submit) catch { case _: RejectedExecutionException => scala.None }

  private val tookUp = new java.util.concurrent.atomic.AtomicBoolean(false)
  /** Whether the take-up [[start]] scheduled has finished — taken up, or failed and left to [[tick]]
   *  to retry: the boot work a worker's readiness waits on. */
  def takeUpSettled: Boolean = tookUp.get

  def start(): Unit = {
    scheduler.execute(() => try tryTakeUp(clock.millis()) finally { tookUp.set(true); drainAndReschedule() })
    ()
  }

  /** A drain, then the one deadline it leaves, if any: a failed take-up's retry, or — a settle of announced pages
   *  failed — another try one `settle` on. */
  private def drainAndReschedule(): Unit = {
    val now = clock.instant()   // the wake's one read: its tick, its next deadline and the schedule of it
    tickAt(now)
    val takeUpRetry = if (model.isEmpty) retryAt else scala.None
    val settleRetry = Option.when(settleFailed.get)(now.plusMillis(settle.toMillis))
    (takeUpRetry ++ settleRetry).minOption.foreach(at => scheduleWake(Some(at), now.toEpochMilli))
  }
  private val settleFailed = new java.util.concurrent.atomic.AtomicBoolean(false)

  // When a model that could not be taken up is next tried, and how long the wait after that one grows to.
  // Touched only on the model's thread.
  private var retryAt: Option[java.time.Instant] = scala.None
  private var retryDelay: FiniteDuration          = IdentityModelService.FirstRetry

  /** What the scheduler runs every `settle`: a take-up retried once its backoff has passed, when the
   *  last one failed — [[current]] tries a take-up only before the first has run, and [[peek]] never
   *  does, so nothing else takes the model up again — then a drain. */
  private[services] def tick(): Unit = tickAt(clock.instant())

  /** [[tick]] at `now`, the instant its unit of work began: the retry's due check, the take-up and the drain. */
  private def tickAt(now: java.time.Instant): Unit = {
    if (retryDue(now)) tryTakeUp(now.toEpochMilli)
    safely("drain", now.toEpochMilli) { val _ = drainAt(now.toEpochMilli) } // the batch drained: a failed drain is logged by safely and retried next tick
  }

  /** A failed take-up's backoff has passed at `now`. */
  private def retryDue(now: java.time.Instant): Boolean = model.isEmpty && retryAt.exists(at => !now.isBefore(at))

  private def tryTakeUp(now: Long, failed: String = "take-up failed"): Unit =
    try takeUpAt(now) catch { case NonFatal(e) => logger.error(s"identity model: $failed: $e", e); takeUpFailed(now) }

  private def takeUpFailed(now: Long): Unit = {
    metrics.takeUpFailed()
    model   = scala.None
    retryAt = Some(java.time.Instant.ofEpochMilli(now).plusMillis(retryDelay.toMillis))
    logger.warn(s"identity model: down — take-up retried in ${retryDelay.toSeconds}s")
    retryDelay = (retryDelay * 2).min(IdentityModelService.MaxRetry)
  }

  /** Drain what has queued, on the calling thread — the scheduler's, or a test's. */
  def drain(): Option[ModelBatch] = drainAt(clock.millis())

  /** [[drain]] at `now`, the instant its unit of work began: the gate, the departures and the history are judged by it. */
  private def drainAt(now: Long): Option[ModelBatch] = model.flatMap { engine =>
    settlePages()
    val scraped = venues.keySet.asScala.toSeq.flatMap(venue => Option(venues.remove(venue)).map(venue -> _))
    val changes = observations.keySet.asScala.toSeq.flatMap(key => Option(observations.remove(key)).map(key -> _.longValue)).toMap
    admit(engine, scraped)
    val (gated, promoted) = inputGate.admit(engine, scraped, now)
    Option.when(IdentityModelService.worthResolving(scraped.size, changes.size, promoted.size))(
      resolveBatch(engine, scraped, changes, gated ++ promoted, now))
  }

  /** The batch a drain resolves: the listings `scrapedSeen` the model takes in and those it lets go, and the changed observations. */
  private def resolveBatch(engine: IncrementalResolver, scraped: Seq[(String, Seq[Listing])],
                           changes: Map[String, Long], scrapedSeen: Seq[Listing], now: Long): ModelBatch = {
    val started = tools.Stopwatch.start()
    val before  = engine.familiesResolved
    // a held listing's stand-in (its version under the key its venue billed it by before) stays until it is taken in
    val standing = inputGate.standing
    val leaving  = IdentityModelService.leaving(scraped, engine.heldAt, standing, inputGate.takeReleasedStandIns())
    // a listing leaving loses its showings, its facts kept while a present listing of the country bills its title -- read
    // afresh from every listing that left on each drain; one back replaces what was kept of it (ListingRetention)
    val (seen, gone) = retention.retaining(engine, scrapedSeen, leaving, now)
    kept(engine, seen, gone, now)
    engine.batch(seen, gone, reads.changedBy(changes, engine.holdsOpen))
    val batch = ModelBatch(scraped.size, changes.size, engine.familiesResolved - before, engine.familyCount, started.seconds,
      engine.sizes, batchReads())
    metrics.batch(batch)
    retention.report(engine)
    batched(batch)
    batch
  }

  /** Settle the announced pages before a drain. A settle that fails (a venue page's read timing out) has touched no engine
   *  state and leaves its pages noted for the next one (`VenuePageIndex.settle`): this drain goes on without them. Thrown on,
   *  it reached `safely`, which rebuilt the whole model from its store -- minutes on US -- over one read. */
  private def settlePages(): Unit = {
    settleFailed.set(false)
    try beforeDrain()
    catch { case NonFatal(e) =>
      settleFailed.set(true)
      logger.warn(s"identity model: settling announced pages failed — retried at the next drain: $e", e)
    }
  }

  /** The kept listings ([[ListingRetention]]): the departed ones' inputs and the kept set, moved on every drain and take-up. */
  private val retention = ListingRetainer.of(retained, normalizer, metrics)

  /** `seen` and `gone`, as they move what `engine` holds, into the history ([[ListingHistoryEntries]]). */
  private def kept(engine: IncrementalResolver, seen: Seq[Listing], gone: Seq[models.ListingKey], now: Long): Unit =
    if (history ne IdentityHistory.Discard) history.append(ListingHistoryEntries.of(engine.held, seen, gone, now, build))

  /** A NEW listing whose venue page is unread (`pageWait`) has its page asked for, once. Whether it is taken in meanwhile
   *  is the input gate's ([[gate]]): held while the read was never attempted, then taken in -- decided Pending on the
   *  page while it stays unread (step 6, the owner 2026-10-31). */
  private def admit(engine: IncrementalResolver, scraped: Seq[(String, Seq[Listing])]): Unit =
    scraped.foreach { (venue, listings) =>
      val heldHere = engine.heldAt(venue)
      listings.filterNot(l => heldHere.contains(l.key)).filter(pageWait.awaiting).foreach(pageWait.request)
    }

  /** Take up the model the store kept, over the archive's listings; what queued meanwhile follows. */
  def takeUp(): Unit = takeUpAt(clock.millis())

  private def takeUpAt(now: Long): Unit = {
    val started = tools.Stopwatch.start()
    val engine  = newModel()
    val present = archive()
    val held    = inputGate.resume(present, now) ++ retention.resumed(present, now)
    engine.restore(held)
    // Each listing taken up whose venue page is unread has it asked, as `admit` asks a new one's: it is decided Pending on
    // the page, and nothing else asks for it -- a kept listing no film row names, or one billed before the take-up whose
    // ask a restart dropped. Never asked, its family's take stayed provisional at rest until some later scrape moved it
    // (Verify scrape recording #10, US kept Alamo Drafthouse listings). The queue keeps one task per page.
    held.filter(pageWait.awaiting).foreach(pageWait.request)
    model = Some(engine)
    retryAt = scala.None; retryDelay = IdentityModelService.FirstRetry
    // The gauges from the moment the model is up, not from its first event.
    val sizes   = engine.sizes
    metrics.batch(ModelBatch(0, 0, engine.familiesResolved, engine.familyCount, started.seconds, sizes, batchReads()))
    retention.report(engine)
    logger.info(s"identity model: taken up — ${engine.heldCount} listings in ${engine.familyCount} families, " +
      s"${engine.familiesResolved} re-resolved (${engine.timings.render}; ${reading()}); ${sizes.render}")
    safely("announce the take-up", now)(takenUp())
  }

  /** Drain what queued into the model, if it has been taken up. */
  private def catchUp(now: Long): Unit = model.foreach (_ => safely("catch up", now) { val _ = drainAt(now) })

  private def safely(what: String, now: Long)(body: => Unit): Unit =
    try body
    catch { case NonFatal(e) =>
      logger.error(s"identity model: $what failed — rebuilding from its store: $e", e)
      metrics.rebuilt()
      tryTakeUp(now, "rebuild failed")
    }
}

object IdentityModelService {
  /** The drain a wake asks for: the burst's start (`burstSince`), when the drain is `due`, and whether it `replace`s the
   *  one already due (none due, or this one sooner -- a deadline never moves one later). */
  final case class WakePlan(burstSince: Long, due: Long, replace: Boolean)

  /** An event at `now` (or the deadline `at`), with a drain due at `dueAt` already and the burst started `burstSince`: a
   *  drain `Quiet` after the event, never more than `settle` after the burst's first. */
  def wakePlan(at: Option[java.time.Instant], now: Long, dueAt: Option[Long], burstSince: Long, settle: FiniteDuration): WakePlan = {
    val started = if (at.isEmpty && dueAt.isEmpty) now else burstSince
    val due     = at.fold(math.min(now + Quiet.min(settle).toMillis, started + settle.toMillis))(_.toEpochMilli)
    WakePlan(started, due, dueAt.forall(already => at.isEmpty || due < already))
  }

  /** Whether a drain of `venues` scrapes, `changes` observations and `promoted` held listings moved anything to resolve. */
  def worthResolving(venues: Int, changes: Int, promoted: Int): Boolean = venues > 0 || changes > 0 || promoted > 0

  /** The keys a drain lets go: each venue's held keys its scrape no longer bills but a held listing stands in for not, and the
   *  stand-ins released since, still `standing` ones aside. */
  def leaving(scraped: Seq[(String, Seq[Listing])], heldAt: String => Set[models.ListingKey], standing: Set[models.ListingKey],
              releasedStandIns: Seq[models.ListingKey]): Seq[models.ListingKey] =
    scraped.flatMap((venue, listings) => heldAt(venue) -- listings.map(_.key) -- standing) ++ releasedStandIns.filterNot(standing)

  /** What is shown of a listing new to the model while its version is held: on its own, Pending on its questions (the
   *  main session's first choice (a), 2026-11-06), or nothing until it is taken in (b). The one place to switch. */
  enum NewWhilePending derives CanEqual {
    case Shown, Hidden
    def shown(held: Seq[ModelInputGate.Held]): Seq[ModelInputGate.Held] = if (this == Shown) held else Nil
  }
  object NewWhilePending {
    /** (b), the main session's switch of 2026-11-06: shown on its own, a listing the site already showed on a film but the
     *  model did not hold was written with no film, and its film came back once it was taken in -- a reversal the gate
     *  made (DE "IF PIGEONS TURNED TO GOLD", 44 min). Hidden, nothing is written for it until it is taken in. */
    val Default: NewWhilePending = Hidden
  }

  /** The wait before a failed take-up is first retried; it doubles with each failure after, up to [[MaxRetry]]. */
  val FirstRetry: FiniteDuration = FiniteDuration(1, TimeUnit.MINUTES)
  val MaxRetry: FiniteDuration   = FiniteDuration(30, TimeUnit.MINUTES)
  /** How long a drain waits after an event for the rest of its burst (never past the `settle` cap after the first). */
  val Quiet: FiniteDuration = FiniteDuration(2, TimeUnit.SECONDS)
}
