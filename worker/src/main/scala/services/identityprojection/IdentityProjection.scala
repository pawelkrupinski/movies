package services.identityprojection

import java.time.{Clock, LocalDateTime, ZoneOffset}
import java.util.Locale

import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal
import scala.util.{Failure, Success, Try}

import models.StoredMovieRecord
import models.{Cinema, ListingKey}
import play.api.Logging
import services.identity.*
import services.identity.measures.{Listing, Resolution}
import services.movies.MovieCache

/** What one projection did: the resolution and the plan (none when it was refused before
 *  them), how many films it wrote and retired, the writes the store declined, and why it was
 *  refused, if it was. A [[IdentityProjection.tick]] also says what it allocated on the projection's writer thread
 *  (`allocatedBytes`), which no meter on its caller's thread can see. */
final case class ProjectionTick(resolution: Option[Resolution], plan: Option[ProjectionPlan], listings: Int, written: Int,
                                retired: Int, declined: Int, refused: Option[String], phases: Seq[ProjectionPhase] = Nil,
                                slotsReused: Int = 0, slotsBuilt: Int = 0, slotMisses: (Int, Int, Int) = (0, 0, 0),
                                scoped: Boolean = false, changed: Seq[ProjectedFilm] = Nil, agreement: ProjectionTick.Agreement = ProjectionTick.Agreement.Read,
                                allocatedBytes: Long = 0) {
  def wroteNothing: Boolean = written == 0 && retired == 0
  /** Whether a film it wrote names a TMDB film whose details are still to come. */
  def awaitsDetails: Boolean = changed.exists(film => ProjectionWrite.awaitsDetails(film.record))
  /** Whether projecting again would find nothing to do: it was taken, wrote nothing, and its agreement read every model
   *  take (`Backlog`: some were left to a later projection's budget). A refused one wrote nothing too, but a model not
   *  ready yet (a boot whose resolve ran past its budget) has every film still to write. */
  def atRest: Boolean = refused.isEmpty && wroteNothing && agreement == ProjectionTick.Agreement.Read
}

object ProjectionTick {
  /** Whether the agreement read every model take, or left some to a later projection's budget. */
  enum Agreement { case Read, Backlog }

  /** `projection`'s tick, saying what it allocated on the thread that ran it (`allocatedBytes`). */
  def measured(projection: => ProjectionTick): ProjectionTick = {
    val (tick, allocated) = tools.ThreadAllocation.of(projection)
    tick.copy(allocatedBytes = allocated)
  }
}

/** One step of a projection: how long it took and what it allocated on the projecting thread (the
 *  details and writes it fans out allocate on their pools' threads, which this does not count). */
final case class ProjectionPhase(name: String, seconds: Double, allocatedBytes: Long) {
  def render: String = f"$name $seconds%.1fs/${allocatedBytes / 1e6}%.0fMB"
}

/** The phases of one projection, in the order they ran. */
private[services] final class ProjectionPhases {
  private var done = Vector.empty[ProjectionPhase]

  def apply[A](name: String)(body: => A): A = {
    val (timed, allocated) = tools.ThreadAllocation.of(tools.Stopwatch.timed(body))
    done :+= ProjectionPhase(name, timed.seconds, allocated)
    timed.value
  }

  private var notes = Vector.empty[String]

  /** A fact about the projection the log line carries beside its phases. */
  def note(text: String): Unit = notes :+= text

  /** Report the phase that ran last, if any, as `mode`'s agreement phase. */
  def reportLastAgreement(metrics: IdentityProjectionMetrics, mode: String): Unit = done.lastOption.foreach(metrics.agreementPhase(mode, _))

  def all: Seq[ProjectionPhase] = done
  def render: String            = (all.map(_.render) ++ notes).mkString(", ")
}

/** Where a projection reports: its films and listings, what moved, a refusal, and how long it took. */
trait IdentityProjectionMetrics {
  def projected(films: Int, listings: Int, regroupings: Regroupings, seconds: Double): Unit
  def refused(reason: IdentityProjectionMetrics.Refusal): Unit
  /** A reconciling projection of the whole corpus changed `films` films a scoped projection would have left as they were. */
  def drifted(films: Int): Unit
  /** Whether a written projection was a reconcile of the whole corpus, and if so whether it could measure its drift
   *  ([[IdentityProjectionMetrics.Reconciliation]]); `drifted` is not called for an unmeasured one. */
  def reconciled(reconciliation: IdentityProjectionMetrics.Reconciliation): Unit
  /** A written projection's change list ([[TakeChange]]): the listings whose TMDB film it moved — the live alarm on match
   *  changes — and those it decided first, each with its basis. */
  def takesChanged(changes: Seq[TakeChange]): Unit
  /** The match changes of a written projection that undid the listing's last film change ([[TakeReversals]]). */
  def takesReversed(reversals: Seq[TakeReversals.Reversal]): Unit = ()
  /** One projection's agreement phase, by its mode ([[IdentityProjection.Mode]]'s label): what it took and allocated on the
   *  projecting thread — the cost the `IdentityAgreementCostRegression` alert compares with its week. */
  def agreementPhase(mode: String, phase: ProjectionPhase): Unit
}

object IdentityProjectionMetrics {
  enum Refusal {
    case Crossing, UnreadableMap, Shrink, NotReady
    /** The projection threw: nothing was written, the stored films keep serving. */
    case Failed
    def label: String = toString.toLowerCase(Locale.ROOT)
  }
  /** What a written projection was as a reconcile: one of the whole corpus that an earlier projection gave the scope to check
   *  its drift against (`Measured`), one with no such scope (`Unmeasured`), or not a reconcile at all. */
  enum Reconciliation {
    case Measured, Unmeasured, NotReconciling
    /** The `measured` label of `reconciles_total` this counts under, none for a projection that was no reconcile. */
    def measuredLabel: Option[String] = this match {
      case Measured       => Some("true")
      case Unmeasured     => Some("false")
      case NotReconciling => None
    }
  }
  val noop: IdentityProjectionMetrics = new IdentityProjectionMetrics {
    def projected(films: Int, listings: Int, regroupings: Regroupings, seconds: Double): Unit = ()
    def refused(reason: Refusal): Unit = ()
    def drifted(films: Int): Unit = ()
    def reconciled(reconciliation: Reconciliation): Unit = ()
    def takesChanged(changes: Seq[TakeChange]): Unit = ()
    def agreementPhase(mode: String, phase: ProjectionPhase): Unit = ()
  }
}

/**
 * THE IDENTITY PROJECTION (docs/design/identity-resolver.md §2, §8 phase 3 = programme phase 5):
 * it replaced the landing's divert / redirect / re-key, the staging fold, the
 * settle's merges and splits and `UnresolvedTmdbReaper`'s concluding (all since deleted). Each projection runs its
 * stages in order, and this class holds only what passes between them — which mode it runs in, when it reconciles, how
 * many shrinks it holds back, what the next projection builds on:
 *
 *  1. READ every venue's accepted listing (`listings`, `IdentityListingIntake`) — the observations — the stored films
 *     (`cache`) and the FilmId map (`filmIds`);
 *  2. RESOLVE them: the identity model's resolution (`resolve`), then the no-matches other film databases agree on
 *     taken (`agreement`);
 *  3. SCOPE ([[ProjectionScoping]]): move the index where its inputs moved, and close what moved over every film it
 *     can reach — the scope this projection drafts (the whole corpus with nothing written to build on);
 *  4. DRAFT ([[ProjectionDrafter]]): each film of the scope planned ([[IdentityProjectionPlan]]: ids by overlap through
 *     the FilmId map, its slots from its listings, every showtime kept), its TMDB details fetched BY ID, titled and keyed;
 *  5. GUARD ([[ProjectionGuard]]): refuse a plan that would empty the site;
 *  6. WRITE ([[ProjectionWrite]]): extend the FilmId map, write the films that changed and retire the ids no film
 *     carries (through the cache's projection funnel, no identity gate), and announce a film whose TMDB answer changed,
 *     once its details are in, to the enrichment chain (IMDb-id recovery, and every rating re-fetched — the record was
 *     built afresh, without its former identity's ratings);
 *  7. REPORT: the take changes ([[ProjectionTakeReports]]), a reconcile's drift ([[ProjectionDrift]]) and the
 *     corpus's suspect takes (`suspects`).
 *
 * `movies` / `movie_slots` / `screenings` keep their shape, so `ReadModelProjector` and every
 * enrichment keyed by the film read them unchanged, and switching the country back leaves rows the
 * landing reads. Every family is resolved on each projection: resolving the whole set is resolving
 * each touched family — at a cost that grows with the answers the store holds (the UK shadow's
 * whole-corpus resolve took 774–835s on 2026-09-28, not the seconds §17.3 measured on an emptier
 * store); only the films that changed are written. A second projection over an unchanged listing set writes nothing (P2).
 */
final class IdentityProjection(
  listings:    () => Seq[(Cinema, Seq[ProjectedListing])],
  resolve:     (() => Seq[Listing]) => Option[IdentityProjection.Resolved],
  cache:       MovieCache,
  filmIds:     FilmIdCounterStore,
  scoping:     ProjectionScoping,
  drafter:     ProjectionDrafter,
  writer:      ProjectionWrite,
  drift:       ProjectionDrift,
  /** How a written projection's take changes are told: the metrics, the change feed, the log and the take history. */
  takeReports: ProjectionTakeReports,
  metrics:     IdentityProjectionMetrics,
  clock:       Clock,
  /** The listings as [[listings]] gives them, read again only where this worker's own scrapes moved them: what a projection
   *  run on those ([[tickChanged]]) reads, leaving what other processes filed to the next periodic [[tick]]. */
  changedListings: () => Seq[(Cinema, Seq[ProjectedListing])],
  /** Handed the listings each resolution was of, so the listings read for the next are the model's objects, not copies. */
  adopt:       Seq[Listing] => Unit = _ => (),
  /** How many projections of a scope run between two of the whole corpus ([[IdentityProjection.ScopedBetweenWhole]]). */
  scopedBetweenWhole: Int = IdentityProjection.ScopedBetweenWhole,
  /** The resolution as projected: the model's, with the no-matches other film databases agree on taken
   *  (`agreement.AgreementStage`), given each listing the resolution decided and the keys of those re-published since
   *  the last projection with a field the model's decisions do not move with (`LiveProjectionIndex.republished`; `None`
   *  when there is no last projection to tell by). */
  agreement:   (Resolution, ListingKey => Option[Listing], Option[Seq[ListingKey]]) => Resolution = (resolution, _, _) => resolution,
  /** Handed each WRITTEN projection of the whole corpus's resolution, as projected, and every listing it decided: what
   *  counts its suspect takes (`SuspectTakeCount.submit`), which must return at once — the count is no part of a projection. */
  suspects:    (Resolution, Seq[Listing]) => Unit = (_, _) => (),
  /** Whether a take the agreement serves is of a cluster that has not settled since this worker started
   *  (`agreement.AgreementStage.unsettledSinceBoot`): a take with no film of one is never written over the film the
   *  store shows ([[BlankHolds]]). */
  unsettledSinceBoot: services.identity.measures.ResolverDecision => Boolean = _ => false,
  /** The projection's one writer thread: every projection runs on it, one at a time, in the order asked (the trigger's,
   *  the reconcile's, an operator's settle), each caller waiting on its own run's future -- no monitor held across a
   *  projection's minutes of archive reads, resolve and Mongo writes. */
  runner:      java.util.concurrent.ExecutorService
) extends Logging {
  private val mapping = new FilmIdMapping(filmIds)
  /** `body` on the projection's one writer thread (`runner`), its answer -- or what it threw -- handed back. Every `var`
   *  below is that thread's alone. */
  private def projecting[A](body: => A): A =
    try runner.submit((() => body): java.util.concurrent.Callable[A]).get()
    catch { case e: java.util.concurrent.ExecutionException => throw e.getCause }
  /** What the last projection left for the next ([[ProjectionProgress]]): the writer thread's alone, moved by pure transitions. */
  private val progress = new java.util.concurrent.atomic.AtomicReference(ProjectionProgress())

  /** What one projection read before resolving — the venues' listings and the stored films — and how it reports;
   *  `previous` is what the last projection left. */
  private final class Run(val mode: IdentityProjection.Mode, val previous: ProjectionProgress, val started: tools.Stopwatch.Started,
                          val phases: ProjectionPhases, val venues: Seq[(Cinema, Seq[ProjectedListing])],
                          val stored: Seq[StoredMovieRecord], val at: java.time.Instant) {
    val listed: Int = venues.iterator.map(_._2.size).sum
    // the listings read, and by venue name: each worked out once, when first asked for
    lazy val read: Seq[Listing] = venues.flatMap(_._2).map(_.listing)
    lazy val byVenue: Seq[(String, Seq[ProjectedListing])] = venues.map { case (c, ls) => c.displayName -> ls }
    // built only when the agreement meets a decision it has not seen: a quiet tick builds none
    lazy val decided: Map[ListingKey, Listing] =
      venues.iterator.flatMap(_._2).map(projected => projected.listing.key -> projected.listing).toMap
  }
  /** The model's resolution the last projection read, and what the agreement made of it: the live takes the staging
   *  publisher reads. Both are shared with the model and the stage, nothing copied. */
  private val lastTaken = new java.util.concurrent.atomic.AtomicReference[Option[IdentityProjection.Projected]](None)
  def lastProjected: Option[IdentityProjection.Projected] = lastTaken.get
  /** The kept index over `counters`: what a spec holds to the index built afresh from the same corpus. */
  private[services] def keptIndex(counters: FilmIdCounters): ProjectionIndex = projecting(scoping.keptIndex(counters))

  /** One projection of what moved. Throws only what reading its inputs throws. */
  def tick(): ProjectionTick = tickAs(IdentityProjection.Mode.Periodic)
  /** One projection of the whole corpus, as the hourly reconciliation is. Throws only what reading its inputs throws. */
  def tickWhole(): ProjectionTick = tickAs(IdentityProjection.Mode.Reconcile)
  private def tickAs(mode: IdentityProjection.Mode): ProjectionTick = projecting {
    ProjectionTick.measured {
      progress.updateAndGet(_.asked)
      project(mode)
    }
  }

  /** A projection of what moved since the last, run as the identity model takes this worker's scrapes in rather than on
   *  the period: its listings read only where this worker's own scrapes moved them ([[changedListings]]), and never the
   *  whole corpus's reconcile or the slot fingerprints' record, which stay with the periodic [[tick]]. */
  def tickChanged(): Option[ProjectionTick] = projecting {
    // With nothing written to build on — a projection refused, failed or declined a write — the next one reads and
    // projects the whole corpus. Until the period has asked for its first, that is the boot's, which waits its turn.
    val state = progress.get
    if (state.hasBuiltOn) Some(project(IdentityProjection.Mode.Changed))
    else Option.when(state.periodAsked)(project(IdentityProjection.Mode.Periodic))
  }

  /** Whether `tick` left nothing for another projection to do: not refused, every write taken, every written film's
   *  TMDB details fetched, its agreement's budget reaching every verdict and take (no `backlog`: a deploy's backfill
   *  goes on by itself, not only as scrapes and answers come). One that did not is tried again ([[EventTrigger.retry]])
   *  — no five-minute period does. */
  def settled(tick: ProjectionTick): Boolean =
    tick.refused.isEmpty && tick.declined == 0 && tick.agreement == ProjectionTick.Agreement.Read &&
      !tick.awaitsDetails

  /** One projection, every line it logs on this thread carrying its id (`projection_id`, the clock's instant at its start),
   *  mode and trigger ([[ProjectionTriggers.next]]) — what ties a tick's take changes, summary and warnings together in VictoriaLogs. */
  private def project(mode: IdentityProjection.Mode): ProjectionTick = {
    trigger = triggers.next(mode)
    // The projection's one read of the clock (CLAUDE.md, "Read once"): its id, its guard's instant and the latest year
    // its titles are read under.
    val at = clock.instant()
    tools.LogFields.within("projection_id" -> at.toString, "projection_mode" -> mode.label,
      "projection_trigger" -> trigger)(projectNow(mode, at))
  }

  /** What asked for each projection, as its `trigger` names it. */
  private val triggers = new ProjectionTriggers
  /** The running projection's trigger ([[ProjectionTriggers.next]]), which its take-change lines name. */
  private var trigger = "deploy"
  /** Note what asks for the projection the caller is about to request: a scrape the model took in, an answer filed, a
   *  stored film another writer moved. The next projection names it as its `trigger` ([[ProjectionTriggers.next]]). */
  def asked(trigger: IdentityProjection.Trigger): Unit = triggers.asked(trigger)

  private def projectNow(mode: IdentityProjection.Mode, at: java.time.Instant): ProjectionTick = {
    // Until this projection has written everything it planned, the next one projects the whole corpus.
    val previous = progress.getAndUpdate(_.begun)
    val started  = tools.Stopwatch.start()
    val phases   = new ProjectionPhases
    val venues   = phases("listings")(if (mode.readsChanged) changedListings() else listings())
    val run      = new Run(mode, previous, started, phases, venues, phases("snapshot")(cache.snapshot()), at)
    mapping.load().fold(why => refuse(run, IdentityProjectionMetrics.Refusal.UnreadableMap, why), resolveAndProject(run, _))
  }

  /** A refusal: counted, logged, and nothing written. */
  private def refuse(run: Run, reason: IdentityProjectionMetrics.Refusal, why: String,
                     resolution: Option[Resolution] = None,
                     stored: ProjectionProgress.StoredFilms = ProjectionProgress.StoredFilms.Unknown): ProjectionTick = {
    metrics.refused(reason)
    // A refusal writes nothing, so what the last projection left is still what the stored films are of.
    progress.updateAndGet(_.refused(stored, run.previous))
    logger.warn(s"identity projection refused (${reason.label}): $why; the stored films keep serving (${run.phases.render})")
    ProjectionTick(resolution, None, run.listed, 0, 0, 0, Some(why), run.phases.all)
  }

  private def resolveAndProject(run: Run, counters: FilmIdCounters): ProjectionTick = {
    val outcome = Try(run.phases("resolve")(resolve(() => run.read)))
    IdentityProjection.answered(outcome) match {
      case IdentityProjection.Answered.Refused(reason, why) => refuse(run, reason, why, stored = ProjectionProgress.StoredFilms.AsLastLeft)
      case IdentityProjection.Answered.Ready(IdentityProjection.Resolved(modelResolution, held, modelled)) =>
        adopt(modelled)
        projectResolution(run, counters, planned(run, counters, modelResolution, held))
    }
  }

  /** The resolution as projected, the scope it moved, and the drafts of that scope. */
  private def planned(run: Run, counters: FilmIdCounters, modelResolution: Resolution,
                      held: Iterable[ListingKey]): IdentityProjection.Planned = {
    val phases = run.phases
    // what a venue re-published with a poster, days or names the model's decisions do not move with — unknown
    // to a projection with nothing to build on, whose index is read afresh
    val republished = Option.when(run.previous.hasBuiltOn)(scoping.republished(run.byVenue))
    val resolution  = phases("agreement")(agreement(modelResolution, key => run.decided.get(key), republished))
    phases.reportLastAgreement(metrics, run.mode.label)
    lastTaken.set(Some(IdentityProjection.Projected(modelResolution, resolution, { val venues = run.venues
      () => venues.iterator.flatMap(_._2).map(_.listing) })))
    val at          = run.at
    if (!run.previous.hasBuiltOn) { scoping.reset(); drafter.forget() }
    val scoped      = scoping(run.venues, run.byVenue, held, resolution.decisions, run.stored, counters,
      ProjectionScoping.Build.of(run.previous, counters), phases, at, unsettledSinceBoot)
    val reconciliation = if (run.mode.reconciles(progress.get.scopedSinceWhole, scopedBetweenWhole)) scoped.reconciled else IdentityProjectionMetrics.Reconciliation.NotReconciling
    val drafted     = drafter.drafted(scoped.draftScope(reconciliation), scoped.changed.keys, scoped.changed.listings,
      scoped.index, run.mode, phases, at)
    IdentityProjection.Planned(resolution, at, scoped, reconciliation, drafted)
  }

  /** The planned projection, held back by the shrink guard or written. */
  private def projectResolution(run: Run, counters: FilmIdCounters,
                                p: IdentityProjection.Planned): ProjectionTick = {
    val scope       = p.drafted.scope
    val scopeStored = IdentityProjection.storedIn(scope, run.stored)
    val refusal     = run.phases("guard")(ProjectionGuard.refusal(p.drafted.draft, scopeStored,
      LocalDateTime.ofInstant(p.at, ZoneOffset.UTC), corpus = run.stored))
    progress.get.held(refusal, ProjectionGuard.Grace) match {
      case Some((why, number)) => heldBack(run, p, why, number)
      case None                => written(run, counters, p, scopeStored, refusal)
    }
  }

  /** The guard held the projection back as the `refusal`-th in a row: what moved under it is still to project. */
  private def heldBack(run: Run, p: IdentityProjection.Planned, why: String, refusal: Int): ProjectionTick = {
    progress.updateAndGet(_.shrunk)
    scoping.carry(p.scoped.updated)
    drafter.discard()
    refuse(run, IdentityProjectionMetrics.Refusal.Shrink, s"$why (refusal $refusal of ${ProjectionGuard.Grace})", Some(p.resolution), ProjectionProgress.StoredFilms.AsLastLeft)
  }

  /** The projection the guard let through (`warned`: the refusal its grace let by), written. */
  private def written(run: Run, counters: FilmIdCounters, p: IdentityProjection.Planned, scopeStored: Seq[StoredMovieRecord],
                      warned: Option[String]): ProjectionTick = {
    warned.foreach(why => logger.warn(s"identity projection: $why — held ${ProjectionGuard.Grace} projections, now written"))
    progress.updateAndGet(_.unshrunk)
    writePlanned(run, counters, p, scopeStored)
      .copy(slotsReused = p.drafted.slots._1, slotsBuilt = p.drafted.slots._2, slotMisses = p.drafted.slotMisses, scoped = !p.drafted.scope.whole)
  }

  /** Write the planned projection, then hand on its suspect takes, check its drift, and — once every write was taken —
   *  move what the next projection builds on. */
  private def writePlanned(run: Run, counters: FilmIdCounters, p: IdentityProjection.Planned,
                           scopeStored: Seq[StoredMovieRecord]): ProjectionTick = {
    import p.drafted.{scope, plan}
    val films = run.stored.size - scopeStored.size + plan.films.size
    val tick  = writer(p.resolution, p.scoped.index, p.drafted.detailed, plan, run.stored, run.listed, films, run.started, run.phases, scope = scope,
      movedElsewhere = p.scoped.movedElsewhere, at = run.at)
    metrics.projected(films, run.listed, plan.regroupings, run.started.seconds)
    val wrote = writer.written(tick.changed)
    val after = IdentityProjection.AfterWrite.of(scope, run.mode, p.reconciliation, p.scoped.moved, tick.declined)
    if (after.handsSuspects) handSuspects(p.resolution, run.read)
    metrics.reconciled(after.reconciled)
    after.drift.foreach(drift(_, p.scoped.changed.keys, p.scoped.index, tick, run.stored))
    // The index holds what was written: a film written counts as moved next time only if another writer moves it. After a
    // declined write the next projection builds it afresh, so it is moved here only to read the change list off it. Told
    // before the commit: whether the stored films hold this process's own takes is what the LAST projection left.
    takeReports(scoping.written(wrote, plan.retired, run.at), p.resolution, run.stored, wrote, scoping.live, trigger,
      progress.get.ownTakes, ProjectionTakeReports.IndexBuild.of(run.previous), at = run.at.toEpochMilli)
    if (after.commits) committed(run, counters.size + plan.counterAdditions.size, scope)
    tick
  }

  /** The corpus's suspect takes, of a projection of the whole of it once written -- what is served, never what the guard
   *  held back -- handed to a count of its own, off this projection's path: never a reason to stop one. */
  private def handSuspects(resolution: Resolution, read: Seq[Listing]): Unit =
    Try(suspects(resolution, read)).failed.foreach(e => logger.warn("identity projection: handing the suspect takes to their count failed", e))

  /** Every write was taken: the next projection builds on what was written, and nothing is carried to it. */
  private def committed(run: Run, counters: Int, scope: ProjectionScope): Unit = {
    progress.updateAndGet(_.committed(scope, run.mode, counters))
    scoping.committed()
    drafter.commit(scope)
  }

  /** [[tick]] — the boot's first projection, of the whole corpus — for a caller that must keep running whatever one
   *  projection throws: a failure is counted and logged, never thrown; whether it [[settled]]. */
  def projectQuietly(): Boolean = quietly(Some(tick()))

  /** The hourly projection of the whole corpus ([[tickWhole]]), a failure logged as [[projectQuietly]]'s is; whether
   *  it [[settled]]. */
  def reconcileQuietly(): Boolean = quietly(Some(tickWhole()))

  /** [[tickChanged]], a failure logged as [[projectQuietly]]'s is; whether it [[settled]] (nothing to project is settled). */
  def tickChangedQuietly(): Boolean = quietly(tickChanged())

  private def quietly(run: => Option[ProjectionTick]): Boolean =
    try run.forall(settled)
    catch { case NonFatal(e) =>
      metrics.refused(IdentityProjectionMetrics.Refusal.Failed)
      logger.error("identity projection failed; the stored films keep serving", e)
      false
    }

}

object IdentityProjection {

  /** How the resolve answered: refused (`reason`, and `why`), or `Ready` with its resolution. */
  enum Answered {
    case Refused(reason: IdentityProjectionMetrics.Refusal, why: String)
    case Ready(resolved: Resolved)
  }

  /** The answer of a resolve that `outcome` is the result of: refused for a family crossing or a model not ready, any other failure thrown on. */
  def answered(outcome: Try[Option[Resolved]]): Answered = outcome match {
    case Failure(crossing: IdentityResolver.FamilyCrossing) => Answered.Refused(IdentityProjectionMetrics.Refusal.Crossing, crossing.getMessage)
    case Failure(other)                                      => throw other
    case Success(None)                                       => Answered.Refused(IdentityProjectionMetrics.Refusal.NotReady, "the identity model is not ready")
    case Success(Some(resolved))                             => Answered.Ready(resolved)
  }

  /** A projection's plan before the guard: the resolution as projected (at `at`), its scope, whether it reconciles
   *  (`reconciliation`: whether it projects the whole corpus to, and with a scope to measure its drift against), and the
   *  scope's drafts. */
  private[services] final case class Planned(resolution: Resolution, at: java.time.Instant, scoped: ProjectionScoping.Scoped,
                                             reconciliation: IdentityProjectionMetrics.Reconciliation, drafted: ProjectionDrafter.Drafted)
  /** What a written projection goes on to do, decided from its scope and its write's answer: hand its suspect takes on, count
   *  a reconcile (`reconciled`: measured, unmeasured or none), check the drift of the scope that `drift`ed under it, and `commit` what the
   *  next projection builds on. */
  final case class AfterWrite(handsSuspects: Boolean, reconciled: IdentityProjectionMetrics.Reconciliation, drift: Option[ProjectionScope], commits: Boolean)

  object AfterWrite {
    /** Of a projection of `scope` run as `mode` that `reconciliation` (with the scope that `moved` to measure its drift
     *  against, when it is `Measured`) and left `declined` films unwritten. */
    private[services] def of(scope: ProjectionScope, mode: Mode, reconciliation: IdentityProjectionMetrics.Reconciliation,
                             moved: Option[ProjectionScope], declined: Int): AfterWrite =
      AfterWrite(scope.whole && mode.periodic, reconciliation,
        moved.filter(_ => reconciliation == IdentityProjectionMetrics.Reconciliation.Measured), declined == 0)
  }

  /** How many periodic projections of a scope run between two of the whole corpus — the reconciliation that would put right
   *  a film a scope missed, and counts it ([[IdentityProjectionMetrics.drifted]]). The worker's projections run on scrapes
   *  and are reconciled by the clock ([[ReconcileEvery]]); this paces [[tick]] alone, which an operator's settle runs. */
  private[services] val ScopedBetweenWhole = 11

  /** How often the worker projects the whole corpus — the reconciliation, the archives' stamps read and the slot
   *  fingerprints recorded. Every other projection runs as the identity model takes this worker's scrapes in. */
  val ReconcileEvery: FiniteDuration = scala.concurrent.duration.Duration(1, java.util.concurrent.TimeUnit.HOURS)

  /** How many take changes one projection logs a line each for; past it, the tick's summary line counts the rest by
   *  kind and basis, and the counter has them all. Ten times the most one tick moved in the week to 2026-10-14 (211,
   *  worker-uk; p50 1, the other countries ≤ 13), so an ordinary bad deploy is logged whole: what a capped line hid
   *  was exactly the drill-down a burst needs. A resolver change re-taking a whole country (~10k listings) still logs
   *  no more than ~2.5 MB of lines. */
  private[services] val TakeChangesLogged = 2000

  /** What asks for a projection of what moved ([[IdentityProjection.asked]]), as its `trigger` names it. */
  enum Trigger(val label: String) {
    /** The identity model took in scrapes that moved it. */
    case Scrape     extends Trigger("scrape")
    /** The agreement filed an answer (a family's, a poster's, a catalogue's, a TMDB find). */
    case Answer     extends Trigger("answer")
    /** Another writer moved a stored film (`MovieCache.onChanged`). */
    case FilmChange extends Trigger("film-change")
  }

  /** The stored films of `stored` that `scope` holds: all of them when it is the whole corpus. */
  private[services] def storedIn(scope: ProjectionScope, stored: Seq[StoredMovieRecord]): Seq[StoredMovieRecord] =
    if (scope.whole) stored else stored.filter(s => scope.films(s.id.value))

  /** What a projection is run as, and so what it reads and does besides projecting. */
  private[services] enum Mode(val label: String) {
    /** The period's projection (and an operator's settle): of what moved, and every [[ScopedBetweenWhole]]-th of the whole
     *  corpus. */
    case Periodic  extends Mode("periodic")
    /** The hourly projection of the whole corpus. */
    case Reconcile extends Mode("whole")
    /** One run as the identity model takes this worker's scrapes in ([[IdentityProjection.tickChanged]]). */
    case Changed   extends Mode("changed")

    /** Whether its listings are read only where this worker's own scrapes moved them. */
    def readsChanged: Boolean = this == Changed
    /** Whether it is one of the period's — the reconcile's included: it records the slot fingerprints, hands a written
     *  projection of the whole corpus's takes to the suspect count, and counts towards the next reconcile. */
    def periodic: Boolean = this != Changed
    /** Whether it projects the whole corpus to reconcile, `scopedSinceWhole` scoped periodic projections having run since
     *  the last: the reconcile always, a periodic one after `between` of them, one run on scrapes never. */
    def reconciles(scopedSinceWhole: Int, between: Int): Boolean = this match {
      case Reconcile => true
      case Periodic  => scopedSinceWhole >= between
      case Changed   => false
    }
  }

  /** What a projection read of the model (`model`) and took after the agreement (`taken`); `read`: the listings it read
   *  (a scoped one's, its scope's), walked afresh by each caller off the projection's thread — the projection's own,
   *  shared, nothing copied. */
  final case class Projected(model: Resolution, taken: Resolution, read: () => Iterator[Listing] = () => Iterator.empty)

  /** A resolution, the listings it decided, and the model's objects of them (none for a resolve of the listings read). */
  final case class Resolved(resolution: Resolution, listings: Iterable[ListingKey], modelled: Seq[Listing] = Nil)
}
