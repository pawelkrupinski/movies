package services.sharecards

import java.time.{Clock, Instant}
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.duration.*

import models.{CardId, Country, ResolvedMovie}
import play.api.Logging
import services.readmodel.ShareCardLedger
import services.tasks.TaskProducer
import models.EnqueueResult
import models.TaskType
import tools.Digest

/**
 * The worker's side of the share cards: what the projection asks ([[ShareCardLedger]]), and the
 * render a `RenderShareCard` task runs.
 *
 * Every render rides the task queue (dedup key = film and inputs, so one render per card however
 * many replicas and triggers ask). A drawn input changing enqueues one; the first-publish gate
 * enqueues one AHEAD of the queue (its enqueue's `claimAhead` — the queue claims oldest first) plus
 * the task that ends its hold; the backfill feeds the rest in bounded batches.
 *
 * A film's card is ONE file, overwritten by each render ([[ShareCardStore]]); what a document's
 * `shareCard` should be is read from that file's stamped version — the latest card, whatever inputs
 * it was drawn from, so a film keeps its old card while the new one renders and switches the moment
 * it lands. Replicas agree because they read the same directory.
 */
class ShareCardService(
  country:  Country,
  store:    ShareCardStore,
  drawing:  ShareCardDrawing,
  outbox:   ShareCardService.Outbox,
  metrics:  ShareCardMetrics,
  clock:    Clock
) extends ShareCardLedger with Logging {
  import ShareCardService.*

  def inputs(movie: ResolvedMovie): ShareCardInputs = MovieCardInputs.of(movie, country)

  // What each card last rendered was drawn from, so the next render can name the parts that moved.
  private val fingerprints = new ConcurrentHashMap[CardId, ShareCardFingerprint]()

  /** The version of the film's card on disk, whatever it was drawn from. */
  def onDisk(filmId: CardId): Option[String] = store.version(store.cardPath(filmId))

  /** The card's version when it is current for exactly these inputs. */
  def existing(next: ShareCardInputs): Option[String] = onDisk(next.filmId).filter(next.acceptableVersions.contains)

  /** True when the film's current card was drawn without a poster although the film has some —
   *  every one failed when it was rendered. The backfill retries those ([[retryPoster]]). */
  def lacksPoster(next: ShareCardInputs): Boolean = existing(next).exists(next.isPosterless)

  /** Queue a render that tries `next`'s posters again for a card drawn without one. */
  def retryPoster(next: ShareCardInputs): EnqueueResult =
    outbox.tasks.enqueue(TaskType.RenderShareCard, s"share-card-poster|${next.filmId}|${next.drawnHash}",
      next.toPayload ++ Map(ReasonsKey -> ShareCardReason.Poster) ++ RenderMode.PosterRetry.payload,
      submittedAt = clock.instant())

  def current(movie: ResolvedMovie): Option[String] = onDisk(movie._id).map(ShareCardFile.url(movie._id, _))

  def readyToPublish(movie: ResolvedMovie): Boolean = existing(inputs(movie)).isDefined

  def requestFirstCard(movie: ResolvedMovie, until: Instant): Unit = {
    // The queue logs a failed enqueue at ERROR and meters it: the answer adds nothing here.
    enqueueRender(inputs(movie), Seq(ShareCardReason.NewFilm), RenderMode.FirstCard): Unit
    // One task per hold, keyed by its end, so a hold renewed after a restart gets its own.
    (outbox.tasks.enqueue(TaskType.ReleaseShareCardHold, s"share-card-hold|${movie._id}|${until.toEpochMilli}",
      Map("filmId" -> movie._id.value), submittedAt = clock.instant(), notBefore = Some(until))): Unit
  }

  def onProjected(movie: ResolvedMovie): Unit = { val _ = request(inputs(movie)) } // the enqueue's outcome is the queue's to report
  def onUnscreened(movie: ResolvedMovie): Unit = ()

  /** Ask for the card of `next` — nothing when it is current, a render otherwise. What a projection
   *  and the backfill both call; `askedAt` is when `next` was read (the backfill's sweep, which may
   *  be a day old), so an older read never supersedes a newer one ([[renderIfLatest]]). */
  def request(next: ShareCardInputs, askedAt: Instant = clock.instant()): Option[EnqueueResult] =
    existing(next) match {
      case Some(_) => ask(next, askedAt); fingerprints.put(next.filmId, next.fingerprint); None
      case None    => Some(enqueueRender(next, reasonsFor(next), askedAt = askedAt))
    }

  // THE LATEST ASK PER FILM. A film's card is one file at one URL naming its version, overwritten by
  // every render, and renders run on several threads: a render of inputs that a newer request has
  // replaced must not land, or — finishing after the newer one — it puts the older picture under
  // the URL `web_movies` names for the newer version, which a preview cache keeps for a year. Kept
  // per process: the worker is one replica, and after a restart nothing is superseded until asked.
  private val latestAsk = new ConcurrentHashMap[CardId, ShareCardService.Ask]()
  private def ask(next: ShareCardInputs, at: Instant): Unit = {
    latestAsk.merge(next.filmId, ShareCardService.Ask(renderKey(next), at), (had, now) => if now.at.isBefore(had.at) then had else now)
    ()
  }

  /** True when a newer request for the film asked for other inputs than `next`. */
  def superseded(next: ShareCardInputs): Boolean = Option(latestAsk.get(next.filmId)).exists(_.key != renderKey(next))

  /** What one render draws: the drawn inputs and the poster candidates it may choose from. */
  private def renderKey(next: ShareCardInputs): String =
    s"${next.drawnHash}|${Digest.sha256Hex(next.posterUrls.mkString("\n")).take(8)}"

  /** The render task's entry: [[render]], unless a newer request superseded `next` (`superseded`,
   *  nothing drawn). No lock is held while it draws (a poster fetch, an encode, a file write): a newer
   *  ask that arrives meanwhile is caught at the card's commit, under the film's file lock, right before
   *  the rename ([[ShareCardStore.writeAtomically]]), and the render ends superseded, writing nothing. */
  def renderIfLatest(next: ShareCardInputs, reasons: Seq[String], mode: RenderMode = RenderMode.Ordinary,
                     askedAt: Option[Instant] = None): String =
    if !superseded(next) then drawnFor(next, reasons, mode, askedAt, Some(() => superseded(next)))
    else {
      logRender(next, ShareCardMetrics.Outcome.Superseded, reasons, detailsMoved = Nil)
      metrics.render(ShareCardMetrics.Outcome.Superseded, reasons)
      ShareCardMetrics.Outcome.Superseded
    }

  def onPendingCardLanded(filmId: CardId): Unit = rescrape(filmId)

  /** The film left the read model: its card, base and poster go now (a file written within the
   *  grace period stays — another replica may be publishing the film again; the daily prune gets it). */
  def onRetired(filmId: CardId): Unit = {
    val gone = store.deleteFilm(filmId, olderThan = clock.instant().minusMillis(ShareCardJanitor.Grace.toMillis))
    gone.foreach(metrics.pruned(_, ShareCardMetrics.PruneReason.Retired))
    fingerprints.remove(filmId)
    latestAsk.remove(filmId)
    ()
  }

  /** Ask Facebook to fetch the film's pages again — no sooner than [[RescrapeDelay]] from now, by
   *  when the card the pages name is on `web_movies`. Into the fleet's queue, never onto the task
   *  queue: the requests are paced there ([[FacebookRescrapeDrain]]), off the render threads. */
  private def rescrape(filmId: CardId): Unit =
    outbox.rescrapes.request(filmId, clock.instant().plusMillis(RescrapeDelay.toMillis))

  /** True when the card `now` differs from the card `before` in more than its rating badges.
   *  Ratings alone never re-scrape: Facebook allows the app 45-105 re-scrapes before refusing it
   *  for an hour (measured 2026-10-11/12), and a new film's rating moves a decimal every few hours
   *  — ratings-only re-draws were 573 of the ~690 changed cards on 2026-10-10, and their
   *  re-scrapes alone held the fleet's queue at that quota. An unreadable version counts as moved. */
  private def movedBeyondRatings(before: String, now: String): Boolean =
    (ShareCardVersion.parse(before), ShareCardVersion.parse(now)) match {
      case (Some(b), Some(n)) => b.picture != n.picture
      case _                  => before != now
    }

  /** True for a film first published by the gate less than [[RecentWindow]] ago — the films people
   *  are sharing, whose previews are worth refreshing when the card changes. */
  private def recent(filmId: CardId): Boolean =
    store.published(store.cardPath(filmId)).exists(_.isAfter(clock.instant().minusMillis(RecentWindow.toMillis)))

  /** Why `next` needs a render: `poster` when the poster its card was drawn from is no longer a
   *  candidate, plus the drawn parts that moved since this process last saw the card. A card this
   *  process has not seen (every card, after a restart) is read from its version on disk instead:
   *  `ratings` when its badges moved, `template` when the rest differs only by the template
   *  version, `backfill` when the rest moved otherwise. `new_film` when the film has no card. */
  def reasonsFor(next: ShareCardInputs): Seq[String] =
    onDisk(next.filmId).flatMap(ShareCardVersion.parse) match {
      case None => Seq(ShareCardReason.NewFilm)
      case Some(had) =>
        val poster = Option.when(!candidatePosterHashes(next).contains(had.posterHash))(ShareCardReason.Poster).toSeq
        val drawn = Option(fingerprints.get(next.filmId)) match {
          case Some(previous) => next.fingerprint.changedFrom(previous)
          // Not seen since boot: the version on disk still tells the ratings from the rest.
          case None =>
            val layout =
              if had.layoutHash == next.layoutHash then Nil
              else if had.layoutHash == next.copy(template = next.template - 1).layoutHash then Seq(ShareCardReason.Template)
              else Seq(ShareCardReason.Backfill)
            layout ++ Option.when(had.ratingsHash != next.ratingsHash)(ShareCardReason.Ratings)
        }
        Some(poster ++ drawn).filter(_.nonEmpty).getOrElse(Seq(ShareCardReason.Backfill))
    }

  private def candidatePosterHashes(next: ShareCardInputs): Seq[String] =
    if next.posterUrls.isEmpty then Seq(ShareCardFile.posterHash(None)) else next.posterUrls.map(url => ShareCardFile.posterHash(Some(url)))

  /** Queue a render of `next`. A first card is placed ahead of the queue's backlog. */
  def enqueueRender(next: ShareCardInputs, reasons: Seq[String], mode: RenderMode = RenderMode.Ordinary,
                    askedAt: Instant = clock.instant()): EnqueueResult = {
    val now = clock.instant()
    ask(next, askedAt)
    outbox.tasks.enqueue(TaskType.RenderShareCard, s"share-card|${next.filmId}|${renderKey(next)}",
      next.toPayload ++ Map(ReasonsKey -> reasons.mkString(","), AskedAtKey -> askedAt.toEpochMilli.toString) ++ mode.payload,
      submittedAt = now, claimAhead = if mode == RenderMode.FirstCard then FirstCardHeadStart else Duration.Zero)
  }

  /** The render task's work: the film's card for `next`, written over its one card file unless it
   *  is current already. A film with posters whose every candidate fails gets a card WITHOUT a
   *  poster (`rendered_no_poster`) — a film with no card could never be shared well, and coverage
   *  would stall on it — versioned as posterless, so the card a working poster later draws
   *  replaces it. [[RenderMode.PosterRetry]] re-tries the posters for such a card; failing again, it stays.
   *
   *  A card with a poster is drawn on its BASE — everything but the rating badges, kept as the
   *  film's one high-quality JPEG under `.base/`, stamped with every non-rating input and the
   *  poster. When the base is current (a ratings change: the commonest re-render) the card is that
   *  base decoded plus the badges (`base_hit`); otherwise the base is rebuilt from the film's cached
   *  POSTER — never from an older base or card, so no card is more than one q95 step from its
   *  poster — and kept (`base_rebuild`). A posterless card is cheap to draw whole (`full`).
   *
   *  [[RenderMode.FirstCard]] marks the first-publish gate's render: the card then records the film's
   *  first publication, which every later card of the film carries forward. */
  def render(next: ShareCardInputs, reasons: Seq[String], mode: RenderMode = RenderMode.Ordinary,
             askedAt: Option[Instant] = None): String = drawnFor(next, reasons, mode, askedAt, superseded = None)

  /** [[render]]; with `superseded`, the card is not written when a newer ask for the film supersedes `next` by its
   *  commit ([[renderIfLatest]]). */
  private def drawnFor(next: ShareCardInputs, reasons: Seq[String], mode: RenderMode, askedAt: Option[Instant],
                       superseded: Option[() => Boolean]): String = {
    import ShareCardMetrics.Outcome
    val before       = onDisk(next.filmId)
    val detailsMoved = Option(fingerprints.get(next.filmId)).fold(Seq.empty[String])(next.fingerprint.detailsChangedFrom)
    val (outcome, card) = drawing.drawn(next, existing(next), askedAt, mode, superseded)
    card.foreach { version =>
      fingerprints.put(next.filmId, next.fingerprint)
      // A recent film's card changed beyond its rating badges: its previews show the old picture.
      if outcome != Outcome.Existing && before.exists(movedBeyondRatings(_, version)) && recent(next.filmId) then rescrape(next.filmId)
    }
    logRender(next, outcome, reasons, detailsMoved)
    metrics.render(outcome, reasons)
    outcome
  }

  /** One line per render, so a burst on the renders panel can be read film by film:
   *  `share card: <filmId> "<title>" <outcome> — <reasons>`, `details` naming the parts that moved. */
  private def logRender(next: ShareCardInputs, outcome: String, reasons: Seq[String], detailsMoved: Seq[String]): Unit = {
    val named = reasons.map {
      case ShareCardReason.Details if detailsMoved.nonEmpty => s"${ShareCardReason.Details}(${detailsMoved.mkString("+")})"
      case reason                                           => reason
    }
    logger.info(s"""share card: ${next.filmId} "${next.title}" $outcome — ${named.mkString(", ")}""")
  }

}

object ShareCardService {
  /** Where the service sends work: the `tasks` queue its renders and holds ride, and the fleet's `rescrapes` queue (paced
   *  there, off the render threads), which tells Facebook a card changed. */
  final case class Outbox(tasks: TaskProducer, rescrapes: ShareCardRescrapes)

  private final case class Ask(key: String, at: Instant)

  val ReasonsKey = "reasons"
  val FirstKey   = "first"
  /** When the render's inputs were asked for (epoch millis) — ordered against the card on disk. */
  val AskedAtKey = "askedAt"
  /** On a render that re-tries the posters of a card drawn without one. */
  val RetryPosterKey = "retryPoster"

  /** How far ahead of the backlog a first card is placed: the queue claims by `submittedAt`, and a
   *  day covers any real backlog. */
  val FirstCardHeadStart: FiniteDuration = 1.day

  /** A re-scrape waits this long: the card's `web_movies` document is rewritten when its render task
   *  completes, and Facebook must find the new URL, not the old. */
  val RescrapeDelay: FiniteDuration = 1.minute

  /** A card change (beyond its ratings) re-scrapes a film's pages during its first week after first publication. */
  val RecentWindow: FiniteDuration = 7.days

  def reasons(payload: Map[String, String]): Seq[String] =
    payload.get(ReasonsKey).toSeq.flatMap(_.split(',')).filter(ShareCardReason.all.contains) match {
      case Seq() => Seq(ShareCardReason.Backfill)
      case some  => some
    }
}
