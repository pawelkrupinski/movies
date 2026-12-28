package services.identitymodel

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicReference

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import models.ListingKey
import play.api.Logging
import tools.FailureRun
import services.identity.*
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.tmdb.PendingListingStore

/**
 * The model's input gate (docs/design/identity-structural-fixes.md, fix 1): a listing VERSION is taken into the model only
 * once each question its own facts lead to ([[ListingReadiness]]) was attempted -- one a broken host turned away
 * included, by design, but a poster only once hashed, known gone or given up on ([[AgreementReadiness]],
 * [[QuestionMemory.admits]]: a failed one retried meanwhile); until then the model keeps the version it
 * holds (none, for a new one) and the questions are asked. The held listings are persisted in `store`, so a take-up resumes
 * them ([[resume]]); a listing held [[ModelInputGate.MaxHold]] is taken in regardless, and counted.
 *
 * One gate for the worker's model ([[IdentityModelService]]) and the drift replay's (`IdentityDrift.Worker`): the replay
 * differs only in the readiness it is handed (its own answers' attempts) and the instant it is handed, never in what is held or when.
 * Read and moved on the model's thread.
 */
final class ModelInputGate(
  readiness: ListingReadiness,
  store:     PendingListingStore,
  metrics:   IdentityModelMetrics = IdentityModelMetrics.Silent,
  maxHold:   java.time.Duration = ModelInputGate.MaxHold
) extends Logging {
  import ModelInputGate.Held

  /** The listings whose newest version the gate holds: an INPUT's cache -- the newest version is the venues', whether it is
   *  ready the answers', and what the model reads meanwhile `store`'s. */
  private val pending = new ConcurrentHashMap[ListingKey, Held]()
  /** The stand-ins of listings promoted since the last drain: let go by the next. */
  private val releasedStandIns = new AtomicReference(Vector.empty[ListingKey])
  /** The keys whose last write to `store` failed -- a hold's row or a release -- written again by the next [[persist]],
   *  from what the gate holds then. A row is otherwise written only as its hold moves, so one lost write was lost for good
   *  and a restart took the unready version in. */
  private val unwritten = new AtomicReference(Set.empty[ListingKey])
  /** The writes to `store` that failed since one last went through: the ERROR is raised on a run of them ([[attempt]]). */
  private val writeFailures = new AtomicReference(Option.empty[FailureRun])

  /** Every held listing's newest version: what the gate's next pass reads the readiness of. */
  def heldVersions: Seq[Listing] = pending.values.asScala.iterator.map(_.newest).toSeq
  /** The held listings new to the model (no version of theirs taken in), by key. */
  def heldNew: Seq[Held] = pending.values.asScala.filter(_.ready.isEmpty).toSeq.sortBy(h => ListingKey.serialised(h.newest.key))
  /** Each held listing's stand-in (its version under the key its venue billed it by before): kept until it is taken in. */
  def standing: Set[ListingKey] = pending.values.asScala.iterator.flatMap(_.standIn).toSet
  /** The stand-ins of the listings promoted since the last call, the record of them cleared. */
  def takeReleasedStandIns(): Seq[ListingKey] = releasedStandIns.getAndSet(Vector.empty)

  /** The gate over a drain's scrapes: each listing billed otherwise than the model holds it -- new, its facts moved, or only
   *  what the stages after the model read (a poster, names, words, days: [[ModelInputGate.billedAlike]]) -- is
   *  taken in only once its own questions were attempted; until then the model keeps the version it holds and the
   *  questions are asked. A listing billed as the model holds it, or no longer billed, is held no more. Then every held
   *  listing whose answers came is promoted. Returns the scraped listings the model takes in, and the promoted ones. */
  def admit(engine: IncrementalResolver, scraped: Seq[(String, Seq[Listing])], now: Long): (Seq[Listing], Seq[Listing]) = {
    val billed   = scraped.iterator.flatMap(_._2.iterator.map(_.key)).toSet
    val gone     = Holding.gone(pending.values.asScala.toSeq, scraped)
    val written  = mutable.ArrayBuffer.empty[PendingListingStore.Pending]
    val released = mutable.ArrayBuffer.empty[ListingKey] ++= gone
    gone.foreach(pending.remove)
    val taken = scraped.flatMap { (venue, listings) => listings.filter(takenIn(engine, venue, _, billed, now, written, released)) }
    val promoted = promote(billed, now)
    released ++= promoted.map(_.key)
    persist(written.toSeq, released.toSeq, now)
    report(now)
    (taken, promoted)
  }

  /** Is `listing`, scraped at `venue`, taken into the model now: billed as the model holds it (or the version it holds
   *  under another key, [[standInFor]]), or none of its own questions open -- its hold, if any, `released`? Else it is
   *  held ([[hold]]). */
  private def takenIn(engine: IncrementalResolver, venue: String, listing: Listing, billed: ListingKey => Boolean, now: Long,
                      written: mutable.ArrayBuffer[PendingListingStore.Pending], released: mutable.ArrayBuffer[ListingKey]): Boolean = {
    val prior = engine.held(listing.key).orElse(standInFor(engine, venue, listing, billed))
    val waits = awaitingOf(prior, listing)
    if waits.isEmpty then { release(listing.key, released); true }
    else { hold(venue, listing, prior, waits, now, written); false }
  }

  /** The questions `listing` waits on: none when billed as the model holds it (`prior`). */
  private def awaitingOf(prior: Option[Listing], listing: Listing): Set[Question] =
    if prior.exists(ModelInputGate.billedAlike(_, listing)) then Set.empty else readiness.awaiting(listing)

  /** The questions `listing` waits on, none once it is overdue: taken in whatever it still waits on. */
  private def awaitingUnless(hold: Holding.Wait, listing: Listing): Set[Question] =
    if hold == Holding.Wait.Overdue then Set.empty else readiness.awaiting(listing)

  /** `key`'s hold, if any, let go: its row `released`. */
  private def release(key: ListingKey, released: mutable.ArrayBuffer[ListingKey]): Unit =
    Option(pending.remove(key)).foreach(_ => released += key)

  /** `listing` held on `waits`, the model reading `prior` (or the version it was held over before) meanwhile ([[Holding.hold]]):
   *  its questions asked and its row `written` when what the model reads moved. */
  private def hold(venue: String, listing: Listing, prior: Option[Listing], waits: Set[Question], now: Long,
                   written: mutable.ArrayBuffer[PendingListingStore.Pending]): Unit = {
    val step = Holding.hold(Option(pending.get(listing.key)), venue, listing, prior, waits, now)
    pending.put(listing.key, step.held)
    step.ask.foreach(readiness.ask(_, _))
    step.log.foreach(logger.info(_))
    written ++= step.row
  }

  /** The billed listings `present` as the gate lets the model take them up: each the store holds pending is read afresh --
   *  ready now (its answers filed while the worker was down), its newest version taken in and its row released; else held
   *  again, its questions asked again, the model reading its last ready version (none, for a new one) -- and a row whose
   *  listing is billed no more released. Idempotent: whether a version is ready is never stored, so a take-up after one
   *  that stopped mid-way reads the same. An unread store holds nothing back: no read is a reason to keep a version out. */
  def resume(present: Seq[Listing], now: Long): Seq[Listing] = {
    pending.clear(); releasedStandIns.set(Vector.empty); unwritten.set(Set.empty); writeFailures.set(None)
    val rows     = readRows()
    val byKey    = rows.iterator.map(r => r.key -> r).toMap
    val steps    = present.map(listing => byKey.get(listing.key).fold(Holding.Resumed.untouched(listing))(resumedOf(listing, _, now)))
    val released = Holding.unbilled(rows, present.iterator.map(_.key).toSet) ++ steps.flatMap(_.released)
    val bootPromoted = steps.flatMap(_.bootPromoted)
    steps.flatMap(_.bounded).foreach(held => metrics.bounded(Seq(held)))
    persist(Nil, released, now)
    if bootPromoted.nonEmpty then metrics.promoted(bootPromoted, IdentityModelMetrics.Phase.Boot)
    logResumed(rows.nonEmpty, released.size, now)
    report(now)
    steps.flatMap(_.listing)
  }

  /** The held listings the store holds, none when it could not be read. */
  private def readRows(): Seq[PendingListingStore.Pending] =
    scala.util.Try(store.read()).fold(
      failed => { logger.warn(s"identity model: the held listings could not be read -- none held: $failed"); Nil }, identity)

  /** `listing`, held pending in `row` when the worker stopped, as the take-up reads it ([[Holding.resumed]]): held again
   *  with its questions asked when it still waits. */
  private def resumedOf(listing: Listing, row: PendingListingStore.Pending, now: Long): Holding.Resumed = {
    val hold  = Holding.overdue(row.since, now, maxHold)
    val waits = awaitingUnless(hold, listing)
    val step  = Holding.resumed(listing, row, waits, hold, now)
    step.hold.foreach { held => pending.put(listing.key, held); readiness.ask(listing, waits) }
    step
  }

  /** The take-up's line, when any row was read: the listings held again on their questions, the oldest twenty named, and
   *  how many released. */
  private def logResumed(anyRows: Boolean, released: Int, now: Long): Unit =
    if anyRows then logger.info(s"identity model: ${pending.size} listing(s) held on their questions resumed, $released released" +
      pending.values.asScala.toSeq.sortBy(_.since).take(20).map(h => s"; ${ModelInputGate.described(h.newest.key)} " +
        s"held ${(now - h.since) / 60000} min on ${h.waits.toSeq.flatMap(_.id).sorted.take(3).mkString(", ")}" +
        (if h.ready.isEmpty then " (no version taken in)" else "")).mkString)

  /** The version the model holds of `listing` under ANOTHER key at its venue -- the same clean title, a key the scrape no
   *  longer bills: the venue re-keyed it (a page the scrape dropped turned its Native key Published, DE Mal seh'n Kino's "IF
   *  PIGEONS TURNED TO GOLD", 2026-11-06). Read as the version the model holds, so the gate holds the re-keyed listing as a
   *  changed one -- its old version served meanwhile -- never as one new to the model, whose film the site lost. */
  private def standInFor(engine: IncrementalResolver, venue: String, listing: Listing, billed: ListingKey => Boolean): Option[Listing] =
    engine.heldAt(venue).iterator.filterNot(billed).flatMap(engine.held).filter(_.cleanTitle.equalsIgnoreCase(listing.cleanTitle))
      .toSeq.sortBy(l => ListingKey.serialised(l.key)).headOption

  /** The held listings, but those `skip` names, whose questions were all attempted: taken in now -- how long each waited
   *  told to the metrics. One still waiting has its failed questions asked again once their backoff ended
   *  ([[ListingReadiness.retry]]). */
  private def promote(skip: ListingKey => Boolean, now: Long): Seq[Listing] = {
    val taken = Holding.candidates(pending.values.asScala.toSeq, skip).flatMap(promoted(_, now))
    val told  = Holding.reported(taken)
    if told.inTime.nonEmpty then metrics.promoted(told.inTime, IdentityModelMetrics.Phase.Drain)
    if told.bounded.nonEmpty then boundedTold(told.bounded, taken.filter(_.late))
    taken.map(_.listing)
  }

  /** Held listings taken in past the bound: counted and warned of. */
  private def boundedTold(heldSeconds: Seq[Double], late: Seq[Holding.Promoted]): Unit = {
    metrics.bounded(heldSeconds)
    logger.warn(Holding.boundedLine(late, s"${maxHold.toMinutes} min"))
  }

  /** `held` taken in when its questions were all attempted or it is overdue -- its stand-in released -- else
   *  [[stillHeld]] ([[Holding.promotion]]). */
  private def promoted(held: Held, now: Long): Option[Holding.Promoted] = {
    val hold     = Holding.overdue(held.since, now, maxHold)
    val decision = Holding.promotion(held, awaitingUnless(hold, held.newest), hold, now)
    decision match {
      case waiting: Holding.Waiting => stillHeld(waiting); None
      case taken: Holding.TakenIn   => tookIn(held, taken); Some(taken.promoted)
    }
  }
  /** A held listing taken in: held no more, and the stand-in it replaces released. */
  private def tookIn(held: Held, taken: Holding.TakenIn): Unit = {
    pending.remove(held.newest.key)
    val _ = releasedStandIns.updateAndGet(_ ++ taken.standIn)
  }
  /** A held listing still waiting: the questions its answers led to asked ([[Holding.Waiting.led]]) and its hold moved to
   *  them, and its failed questions asked again -- a failed poster holds the listing (QuestionMemory.admits): asked again here
   *  once its backoff ends. Left to the agreement's queue, the led ones were answered only after the bound had taken the
   *  listing in (DE, US, image 5ec9cf7, 2026-11-06). */
  private def stillHeld(waiting: Holding.Waiting): Unit = {
    waiting.led.foreach(readiness.ask(waiting.held.newest, _))
    waiting.moved.foreach(moved => pending.put(moved.newest.key, moved))
    readiness.retry(waiting.held.newest, waiting.waits)
  }

  /** How many listings the gate holds and how long the oldest has waited at `now`. */
  private def report(now: Long): Unit = {
    val oldest = pending.values.asScala.iterator.map(_.since).minOption
    metrics.held(pending.size, oldest.fold(0.0)(since => (now - since).max(0L) / 1000.0))
  }

  /** A write of the held listings, with every key whose last write failed written again as the gate holds it now (its row,
   *  or its release): one that fails is logged, never the drain's failure, and its keys are written again by the next. */
  private def persist(written: Seq[PendingListingStore.Pending], released: Seq[ListingKey], now: Long): Unit = {
    val write = Holding.write(written, released, unwritten.get, key => Option(pending.get(key)))
    if !write.isEmpty then {
      val sent = attempt(write, now)
      val _ = unwritten.updateAndGet(Holding.unwrittenAfter(_, write, sent))
    }
  }

  /** `write` sent to the store: whether it went through; a failure is logged, never the drain's: a WARN while the next drain
   *  writes it again, the ERROR once it has failed [[FailureRun.GiveUpAfterFailures]] times over [[FailureRun.GiveUpAfterMillis]]
   *  (the held listings then lost to a restart, the backstop's alert blind to it). */
  private def attempt(write: Holding.Write, now: Long): Holding.Sent =
    scala.util.Try(store.update(write.rows, write.gone)).fold(
      e => {
        val run  = FailureRun.failed(writeFailures.getAndUpdate(previous => Some(FailureRun.failed(previous, now))), now)
        val line = s"identity model: the held listings could not be written -- written again at the next drain (${run.count} in a row): $e"
        if run.attempt == FailureRun.Attempt.GaveUp then logger.error(line) else logger.warn(line)
        Holding.Sent.Failed
      },
      _ => { writeFailures.set(None); Holding.Sent.Went })
}

object ModelInputGate {
  /** What a gate is set up with besides its gauges: whether a listing's questions are answered (`readiness`),
   *  where the held listings are persisted (`store`), and the backstop (`maxHold`). The store is
   *  always handed in ([[Settings.inMemory]] for one in memory); always ready and the default backstop by default. */
  final case class Settings(readiness: ListingReadiness = ListingReadiness.Always,
                            store: PendingListingStore,
                            maxHold: java.time.Duration = MaxHold)
  object Settings {
    /** Every listing ready at once, the held ones kept in memory, the backstop the default one: a fresh store each call. */
    def inMemory: Settings = Settings(store = new PendingListingStore.InMemory())
  }

  /** The gate `settings` set up, reporting to `metrics`. */
  def of(settings: Settings, metrics: IdentityModelMetrics): ModelInputGate =
    new ModelInputGate(settings.readiness, settings.store, metrics, settings.maxHold)

  /** A listing's key as a log line names it: its venue and raw title, never the serialised key, whose NUL separators
   *  turned the drift replay's log binary to grep (the drift check read no verdict, run 42230476293). */
  def described(key: ListingKey): String = s"${key.venue} | ${key.rawTitle}"

  /** Is `now` billed exactly as the model holds `was`: equal, and alike in what [[Listing]]'s equality leaves out and the
   *  stages after the model read ([[Listing.movedOutsideEquality]]: its poster, names, words, screening days)? Only then is
   *  it let through unasked. Equality alone let a listing re-published with a new poster straight in: the agreement read
   *  the unhashed poster off the model's listing, waited on it, and the cluster was served the model's "no film" until its
   *  filing restored the take (prod 2026-11-11, image 4061cc3: UK Odeon "Disco" x5 for 3 s, "Touché" x5 for 10 s, as
   *  Odeon's posters first arrived). Held instead, the version the model holds -- and its take -- stands until the new
   *  one's questions are answered (the owner: "they should stay the same until all is resolved for the new one"). */
  def billedAlike(was: Listing, now: Listing): Boolean = was == now && !Listing.movedOutsideEquality(was, now)

  /** How long the input gate holds a listing at most: its questions are asked ahead of the queue and wait one attempt each,
   *  so a hold past this is a question the queue does not reach -- taken in, counted, and paged on by the alert's count. */
  val MaxHold: java.time.Duration = java.time.Duration.ofMinutes(10)

  /** A listing whose newest version (`newest`, billed at `venue`) the gate holds on `waits` since `since`; the model reads
   *  `ready` meanwhile -- none for a listing new to it. */
  final case class Held(venue: String, newest: Listing, ready: Option[Listing], waits: Set[Question], since: Long) {
    /** The key the model reads meanwhile when it is another listing's: the one this listing was billed under before its
     *  venue re-keyed it (a page dropped, a title re-cased) -- kept in the model until this one is taken in. */
    def standIn: Option[ListingKey] = ready.map(_.key).filterNot(_ == newest.key)
  }
}
