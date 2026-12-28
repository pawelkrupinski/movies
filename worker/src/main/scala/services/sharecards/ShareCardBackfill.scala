package services.sharecards

import java.time.{Clock, Instant}

import models.{CardId, ResolvedMovie}
import play.api.Logging
import tools.concurrent.AtomicState
import models.{DomainEvent, TaskFinished}
import services.readmodel.ReadModelReader
import services.tasks.TaskProducer
import models.EnqueueResult
import models.TaskType

/**
 * Renders the cards no input change asked for — every film on screen at boot (the first rollout, a
 * template bump, a restart after the directory was lost) and, daily, whatever slipped through — and
 * publishes `kinowo_worker_share_cards_coverage_ratio`. Driven by events alone, with no task or
 * timer of its own:
 *
 *  - A PRUNE PASS SWEEPS. The first `PruneShareCards` pass to finish after boot (the budget pass,
 *    minutes in) and every daily prune read the corpus once and remember the films whose card is
 *    missing, and those drawn without their poster. The daily sweep follows its prune, so the films
 *    that left the screens are gone from the directory before it looks. A sweep whose read fails is
 *    due again at the next pass.
 *  - A FINISHED RENDER MAKES ROOM. What a sweep found missing goes onto the queue only while fewer
 *    than `maxBacklog` renders wait, each finished render letting the next one in ([[ShareCardBackfill.onTaskFinished]]) — so a cold start
 *    trails the scrapes instead of flooding the queue. A render dropped after its attempts finishes
 *    nothing, so every prune pass tops up too: a stalled drip waits ten minutes at most.
 *  - THE PROJECTION KEEPS THE FILM LIST CURRENT. Each film it projects replaces the sweep's inputs
 *    for it, and a film that leaves the screens is forgotten ([[BackfilledShareCardLedger]]). So
 *    the backfill never renders a sweep's stale inputs over a newer card — under the URL `web_movies`
 *    names for the newer one, which a preview cache then keeps for a year — and the gauge never
 *    counts a film whose run ended as one missing its card.
 *
 * THE GAUGE is the share of films on screen whose card for their latest inputs is on disk. Each
 * event re-checks only the film it is about, so publishing costs one file read, not one per film.
 *
 * ONE WRITER. Every event is handed to `writer` -- one thread in production -- which alone reads and writes the
 * backfill's state and does its reads and enqueues (the queue's count, the card files, the read model's sweep). A
 * caller only hands over: the projection, which tells it of each film it writes, never waits on a sweep, a count or a
 * file read here. An event's instant is read when it happens, not when the writer gets to it.
 */
class ShareCardBackfill(
  service:    ShareCardService,
  reader:     ReadModelReader,
  queue:      TaskProducer,
  metrics:    ShareCardMetrics,
  clock:      Clock,
  // The backfill's one writer: a single thread in production, the caller's own in a spec that wants each event done
  // before it looks.
  writer:     java.util.concurrent.Executor,
  maxBacklog: settings.ShareCardBackfillMaxBacklog = settings.ShareCardBackfillMaxBacklog(ShareCardBackfill.DefaultMaxBacklog)
) extends Logging {
  import ShareCardBackfill.{Answer, BackfillState, Coverage, Tracked}

  // Everything the backfill remembers, as one immutable value changed by [[BackfillState]]'s pure steps; the writer
  // reads it, decides, and swaps the next value in.
  private val state = new AtomicState(BackfillState.empty)

  /** A prune pass finished: sweep when one is due — the first since boot, a daily one, or one
   *  after a sweep whose read failed — and top the queue up. */
  def afterPrune(mode: PruneMode): Unit = written("a prune pass") {
    state.update(_.dueAfterPrune(mode))
    if state.get.sweepDue then sweep()
    topUp()
  }

  /** A render finished: re-check its film's card, and let the next missing one in. */
  def afterRender(filmId: CardId): Unit = written(s"the render of $filmId") {
    recheck(filmId); publish()
    topUp()
  }

  /** The projection wrote `movie`'s document: its inputs are now the latest for its card. The event's instant is read
   *  here, not when the writer gets to it. */
  def onProjected(movie: ResolvedMovie): Unit = {
    val film = Tracked(service.inputs(movie), clock.instant())
    written(s"the projection of ${movie._id}") {
      state.update(_.projected(movie._id, film))
      recheck(movie._id)
      publish()
    }
  }

  /** The film left the screens: no card is expected of it any more. */
  def onRetired(filmId: CardId): Unit = retired(filmId, clock.instant())

  /** The film left the screens at `at`. */
  private def retired(filmId: CardId, at: Instant): Unit =
    written(s"the retirement of $filmId") {
      state.update(_.retired(filmId, at))
      publish()
    }

  /** `event` handed to the writer; a failure is logged there, never lost with the task. */
  private def written(what: String)(event: => Unit): Unit =
    writer.execute(() =>
      try event
      catch { case scala.util.control.NonFatal(e) => logger.error(s"share cards backfill: $what failed: ${e.getMessage}", e) })

  /** Enqueue what the last sweep found missing while the render backlog has room: the pending films while the room
   *  lasts, then a retry of the posterless ones in what room is left. */
  private def topUp(): Unit =
    if state.get.hasBacklogWork then tools.WarnedRead.option(logger, "share cards backfill: the render backlog count")(queue.waitingCount(TaskType.RenderShareCard)).foreach { backlog =>
      val roomLeft = drain(maxBacklog.value - backlog)
      publish()
      retryPosterless(roomLeft)
    }

  /** One pending film a time, each asked for with the film's latest inputs: the room left. */
  @scala.annotation.tailrec
  private def drain(room: Int): Int =
    state.modify(_.nextPending(room)) match {
      case None       => room
      case Some(film) => drain(room - askFor(film))
    }

  // The film's latest inputs: a projection since the sweep may have rendered their card already. How many renders it enqueued.
  private def askFor(filmId: CardId): Int =
    state.get.tracked.get(filmId).fold(0) { film =>
      val answer = Answer.of(service.request(film.inputs, askedAt = film.readAt))
      if answer.recheck then recheck(filmId)
      answer.enqueued
    }

  /** Retry, in the room left, the films whose card was drawn without its poster. */
  private def retryPosterless(room: Int): Unit = {
    // `lacksPoster` holds only while the card on disk is still the sweep's inputs' own.
    val lacking = state.get.posterless.filter(service.lacksPoster)
    state.modify(_.retrying(lacking, room)).foreach(service.retryPoster)
  }

  private def sweep(): Unit = {
    val sweptAt = clock.instant()
    // Both reads must be whole. An unread `web_movies` used to come back empty and pass as
    // "no film expects a card": the sweep then ENDED — coverage cleared, nothing pending,
    // and no retry until the next sweep a day later.
    val read = for
      screenings <- reader.findAllScreeningRefsChecked()
      movies     <- reader.findAllMoviesChecked()
    yield (screenings, movies)
    read.answered.fold(logger.warn(s"share cards backfill: read-model read ${read.explain} — sweep skipped, retried at the next prune pass."))(
      (screenings, movies) => applySweep(screenings.map(_.filmId), movies, sweptAt))
  }

  /** Read what the disk holds of the films a sweep kept, decide what is left to ask for, and swap that in. */
  private def applySweep(screened: Seq[CardId], movies: Seq[ResolvedMovie], sweptAt: Instant): Unit = {
    val before   = state.get
    val onScreen = ShareCardBackfill.onScreen(screened, movies)
    val kept     = ShareCardBackfill.retained(onScreen.map(movie => movie._id -> service.inputs(movie)), before.tracked, before.departed, sweptAt)
    val disk     = kept.map { case (id, film) => id -> ShareCardBackfill.Disk.of(film.inputs, service.existing(film.inputs)) }
    val plan     = ShareCardBackfill.sweepOf(onScreen.map(_._id), kept, disk)
    state.update(_.swept(kept, plan))
    publish()
    logger.info(s"share cards backfill: ${plan.pending.size} of ${kept.size} cards missing, ${plan.posterless.size} drawn without their poster.")
  }

  /** Whether the tracked film's card for its latest inputs is on disk. */
  private def recheck(filmId: CardId): Unit = {
    val covered = state.get.tracked.get(filmId).map(film => service.existing(film.inputs))
    covered.foreach(onDisk => state.update(_.covering(filmId, onDisk)))
  }

  // Not before the first sweep: until then the projection's films are only those it happened to touch.
  // With none on screen the sample is withdrawn, not published: left as it was, the gauge froze at whatever
  // the last film to leave had left it at; read as full coverage, a wiped or failed web_screenings read
  // (which tracks nothing either) silenced ShareCardCoverageLow and ShareCardCoverageAbsent alike.
  private def publish(): Unit = state.get.coverage match {
    case Coverage.NotSwept     => ()
    case Coverage.NoneOnScreen => metrics.coverageUnknown()
    case Coverage.Share(ratio) => metrics.coverage(ratio)
  }
}

object ShareCardBackfill {

  /** Everything the backfill remembers between events; every step is pure, the backfill swaps the next value in. */
  private[sharecards] final case class BackfillState(
    // Each film on screen: its card inputs as last read, by a sweep or a projection.
    tracked:    Map[CardId, Tracked],
    // The tracked films whose card for those inputs is not on disk.
    uncovered:  Set[CardId],
    // Films that left the screens since the last sweep, and when: a sweep whose read began before they left must not
    // bring them back.
    departed:   Map[CardId, Instant],
    // The films the last sweep found without their card, in its order, not yet asked for.
    pending:    Vector[CardId],
    // Films whose card was drawn without a poster because every poster failed: re-tried once per sweep -- a day, and at
    // every boot -- which is the backoff: a cinema origin that was down usually comes back.
    posterless: List[ShareCardInputs],
    sweep:      Sweeping
  ) {
    def sweepDue: Boolean = sweep != Sweeping.Done
    def dueAfterPrune(mode: PruneMode): BackfillState = (mode, sweep) match {
      case (PruneMode.Daily, Sweeping.Done) => copy(sweep = Sweeping.Due)
      case _                                => this
    }
    def projected(filmId: CardId, film: Tracked): BackfillState = copy(tracked = tracked + (filmId -> film))
    def retired(filmId: CardId, at: Instant): BackfillState = copy(tracked = tracked - filmId, uncovered = uncovered - filmId, departed = departed + (filmId -> at))
    /** What the disk holds of the film's card for its latest inputs. */
    def covering(filmId: CardId, onDisk: Option[String]): BackfillState = copy(uncovered = if onDisk.isDefined then uncovered - filmId else uncovered + filmId)
    def swept(kept: Map[CardId, Tracked], plan: Sweep): BackfillState =
      copy(tracked = kept, departed = Map.empty, uncovered = plan.uncovered, pending = plan.pending, posterless = plan.posterless, sweep = Sweeping.Done)
    def hasBacklogWork: Boolean = pending.nonEmpty || posterless.nonEmpty
    /** The next pending film, while `room` lasts. */
    def nextPending(room: Int): (BackfillState, Option[CardId]) =
      pending match {
        case next +: rest if room > 0 => (copy(pending = rest), Some(next))
        case _                        => (this, None)
      }
    /** The posterless films still `lacking` their poster that fit in `room`, and the state without them. */
    def retrying(lacking: List[ShareCardInputs], room: Int): (BackfillState, List[ShareCardInputs]) = {
      val (retry, rest) = lacking.splitAt(math.max(room, 0))
      (copy(posterless = rest), retry)
    }
    /** What the gauge shows: nothing before the first sweep, withdrawn with no film tracked, else the share covered. */
    def coverage: Coverage =
      if sweep == Sweeping.First then Coverage.NotSwept
      else if tracked.isEmpty then Coverage.NoneOnScreen
      else Coverage.Share((tracked.size - uncovered.size).toDouble / tracked.size)
  }

  /** Where the sweeps stand: the first since boot still owed, another owed (a daily prune passed, or a read failed), or none. */
  private[sharecards] enum Sweeping derives CanEqual { case First, Due, Done }

  /** The coverage gauge's reading: not published before the first sweep, withdrawn with no film on screen, else the share
   *  of films on screen whose card is on disk. */
  private[sharecards] enum Coverage {
    case NotSwept, NoneOnScreen
    case Share(ratio: Double)
  }

  private[sharecards] object BackfillState {
    val empty: BackfillState = BackfillState(Map.empty, Set.empty, Map.empty, Vector.empty, Nil, Sweeping.First)
  }

  /** What the render queue answered a film's request: the card was already there (look again), a render was enqueued, or neither. */
  private[sharecards] enum Answer derives CanEqual {
    case Recheck, Enqueued, Other
    def recheck: Boolean = this == Recheck
    def enqueued: Int    = if this == Enqueued then 1 else 0
  }
  private[sharecards] object Answer {
    def of(requested: Option[EnqueueResult]): Answer = requested match {
      case None                      => Recheck
      case Some(EnqueueResult.Added) => Enqueued
      case Some(_)                   => Other
    }
  }


  /** What drives the backfill, on the task framework's completion event. By name: the backfill is
   *  built at the first event, not when the wiring subscribes. */
  def onTaskFinished(backfill: => ShareCardBackfill): PartialFunction[DomainEvent, Unit] =
    Function.unlift(trigger).andThen(triggered(_, backfill))

  private def triggered(trigger: Trigger, backfill: ShareCardBackfill): Unit = trigger match {
    case Trigger.Prune(mode)    => backfill.afterPrune(mode)
    case Trigger.Render(filmId) => backfill.afterRender(filmId)
  }

  /** What a finished prune pass or render asks of the backfill. */
  enum Trigger {
    case Prune(mode: PruneMode)
    case Render(filmId: CardId)
  }

  /** The backfill's trigger for a task completion, if it is one. */
  def trigger(event: DomainEvent): Option[Trigger] = event match {
    case TaskFinished(TaskType.PruneShareCards, _, payload) =>
      Some(Trigger.Prune(if payload.get(PruneShareCardsWork.ModeKey).contains(PruneShareCardsWork.Budget) then PruneMode.Budget else PruneMode.Daily))
    case TaskFinished(TaskType.RenderShareCard, _, payload) =>
      ShareCardInputs.fromPayload(payload).map(inputs => Trigger.Render(inputs.filmId))
    case _ => None
  }

  /** A film's card inputs, and when they were read. */
  private[sharecards] final case class Tracked(inputs: ShareCardInputs, readAt: Instant)

  /** What the disk holds of a tracked film's card for its inputs: whether one is there, and whether it was drawn without its poster. */
  private[sharecards] final case class Disk(covered: Boolean, posterless: Boolean)
  private[sharecards] object Disk {
    def of(inputs: ShareCardInputs, existing: Option[String]): Disk = Disk(existing.isDefined, existing.exists(inputs.isPosterless))
  }

  /** The `movies` whose film is among the `screened` ones. */
  private[sharecards] def onScreen(screened: Seq[CardId], movies: Seq[ResolvedMovie]): Seq[ResolvedMovie] = {
    val ids = screened.toSet
    movies.filter(movie => ids(movie._id))
  }

  /** What a sweep leaves to ask for: the tracked films with no card, those of them on screen in the sweep's order, and
   *  the inputs of the cards drawn without their poster. */
  private[sharecards] final case class Sweep(uncovered: Set[CardId], pending: Vector[CardId], posterless: List[ShareCardInputs])

  /** The films tracked after a sweep that read `onScreen` at `sweptAt`: those on screen that did not leave since the read
   *  began (what the projection reported after it is fresher than the read), and any the projection tracked after it. */
  private[sharecards] def retained(onScreen: Seq[(CardId, ShareCardInputs)], tracked: Map[CardId, Tracked],
                                   departed: Map[CardId, Instant], sweptAt: Instant): Map[CardId, Tracked] = {
    val left = departed.collect { case (filmId, at) if !at.isBefore(sweptAt) => filmId }.toSet
    onScreen.iterator.filterNot { case (id, _) => left(id) }.map { case (id, inputs) => id -> Tracked(inputs, sweptAt) }.toMap ++
      tracked.filter { case (_, film) => film.readAt.isAfter(sweptAt) }
  }

  /** The sweep over the `kept` films given what the disk holds of each (`disk`). */
  private[sharecards] def sweepOf(onScreenIds: Seq[CardId], kept: Map[CardId, Tracked], disk: Map[CardId, Disk]): Sweep = {
    val uncovered = kept.keysIterator.filterNot(id => disk(id).covered).toSet
    Sweep(uncovered, onScreenIds.filter(uncovered).toVector, kept.iterator.collect { case (id, film) if disk(id).posterless => film.inputs }.toList)
  }

  /** No backfill enqueue while this many renders already wait (`KINOWO_SHARE_CARD_BACKFILL_MAX_BACKLOG`). */
  val DefaultMaxBacklog: Int = 40

  /** Events the writer holds at most before a caller waits for room: a whole corpus's projections over, so the
   *  wait is a backstop a derivation pass's burst never reaches. */
  val WriterQueue: Int = 100_000
}

/** The ledger the projection talks to: the service's, with the backfill told which films are on
 *  screen with which inputs — the events that keep its film list current between sweeps. */
final class BackfilledShareCardLedger(service: ShareCardService, backfill: ShareCardBackfill) extends services.readmodel.ShareCardLedger {
  def current(movie: ResolvedMovie): Option[String]                    = service.current(movie)
  def readyToPublish(movie: ResolvedMovie): Boolean                    = service.readyToPublish(movie)
  def requestFirstCard(movie: ResolvedMovie, until: Instant): Unit     = service.requestFirstCard(movie, until)
  def onPendingCardLanded(filmId: CardId): Unit                        = service.onPendingCardLanded(filmId)
  def onProjected(movie: ResolvedMovie): Unit                          = { service.onProjected(movie); backfill.onProjected(movie) }
  def onUnscreened(movie: ResolvedMovie): Unit                         = { service.onUnscreened(movie); backfill.onRetired(movie._id) }
  def onRetired(filmId: CardId): Unit                                  = { service.onRetired(filmId); backfill.onRetired(filmId) }
}
