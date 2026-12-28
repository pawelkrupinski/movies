package services.identitymodel

import models.ListingKey
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.tmdb.PendingListingStore

/**
 * How the input gate's held listings move ([[ModelInputGate]]): every decision a pure function of values the gate
 * already read -- what it holds, what the readiness answered, the instant of the unit of work -- returning a value that
 * says what to hold, ask, write and count. The gate reads, calls one of these, and dispatches on the answer.
 */
object Holding {
  import ModelInputGate.Held

  /** How long a listing has waited against the backstop: in time, or held past `maxHold` (then taken in whatever it still waits on). */
  enum Wait derives CanEqual { case InTime, Overdue }

  def overdue(since: Long, now: Long, maxHold: java.time.Duration): Wait = if now - since >= maxHold.toMillis then Wait.Overdue else Wait.InTime

  /** Whether a write of the held listings went through the store. */
  enum Sent derives CanEqual { case Went, Failed }

  /** The keys `held` lists for a venue that the venue's scrape no longer bills: held no more. */
  def gone(held: Seq[Held], scraped: Seq[(String, Seq[Listing])]): Seq[ListingKey] =
    scraped.flatMap { (venue, listings) =>
      val keys = listings.iterator.map(_.key).toSet
      held.filter(h => h.venue == venue && !keys(h.newest.key)).map(_.newest.key)
    }

  /** The held listings, but those `skip` names, in key order: the ones a drain's promotion looks at. */
  def candidates(held: Seq[Held], skip: ListingKey => Boolean): Seq[Held] =
    held.filterNot(h => skip(h.newest.key)).sortBy(h => ListingKey.serialised(h.newest.key))

  /** The questions `held`'s listing waits on now that it did not when last asked -- those its answers led to. */
  def led(held: Held, waits: Set[Question]): Option[Set[Question]] = Some(waits -- held.waits).filter(_.nonEmpty)

  /** What holding a scraped listing does: the `held` entry, the questions to `ask` (of which listing), the line to `log`
   *  and the `row` to write when what the model reads meanwhile moved. */
  final case class Hold(held: Held, ask: Option[(Listing, Set[Question])], log: Option[String],
                        row: Option[PendingListingStore.Pending])

  /** `listing`, scraped at `venue`, held on `waits` (`was`: what the gate held of it), the model reading `prior` (or the
   *  version it was held over before) meanwhile. Held so already and billed alike: only the questions its answers led to
   *  are asked; else all of them, and the hold logged. */
  def hold(was: Option[Held], venue: String, listing: Listing, prior: Option[Listing], waits: Set[Question], now: Long): Hold = {
    val held   = Held(venue, listing, was.flatMap(_.ready).orElse(prior), waits, was.fold(now)(_.since))
    val alike  = was.filter(w => ModelInputGate.billedAlike(w.newest, listing))
    val ask    = alike.fold(Option(listing -> waits))(w => led(w, waits).map(w.newest -> _))
    val log    = Option.when(alike.isEmpty)(
      s"identity model: held ${ModelInputGate.described(listing.key)} on ${waits.size} question(s) of its own " +
        s"(${waits.toSeq.flatMap(_.id).sorted.take(3).mkString(", ")}); the model ${if prior.isDefined then "keeps the version it holds" else "holds no version of it"}")
    val row    = Option.when(!was.exists(_.ready == held.ready))(PendingListingStore.Pending(listing.key, held.ready, held.since))
    Hold(held, ask, log, row)
  }

  /** A held listing taken in: its newest version, whether past the bound (`late`), and how long it was held. */
  final case class Promoted(listing: Listing, late: Boolean, heldSeconds: Double)

  /** What a drain's promotion does with one held listing. */
  sealed trait Promotion
  /** Still waiting on `waits`: the questions its answers led to asked and its hold moved to them, its failed ones asked again. */
  final case class Waiting(held: Held, waits: Set[Question]) extends Promotion {
    def led: Option[Set[Question]] = Holding.led(held, waits)
    def moved: Option[Held]        = Option.when(waits != held.waits)(held.copy(waits = waits))
  }
  /** Taken in: its stand-in released. */
  final case class TakenIn(promoted: Promoted, standIn: Option[ListingKey]) extends Promotion

  def promotion(held: Held, waits: Set[Question], hold: Wait, now: Long): Promotion =
    if waits.nonEmpty then Waiting(held, waits)
    else TakenIn(Promoted(held.newest, hold == Wait.Overdue, (now - held.since) / 1000.0), held.standIn)

  /** How long each promoted listing waited, told to the metrics: those taken in time, and those past the bound. */
  final case class Reported(inTime: Seq[Double], bounded: Seq[Double])
  def reported(taken: Seq[Promoted]): Reported = {
    val (bounded, inTime) = taken.partition(_.late)
    Reported(inTime.map(_.heldSeconds), bounded.map(_.heldSeconds))
  }

  /** The warning for the listings taken in past the bound, each named by venue and raw title (the first 20): the alert
   *  `IdentityInputGateWaitsLong` points here to say WHICH listings waited. */
  def boundedLine(late: Seq[Promoted], bound: String): String =
    s"identity model: ${late.size} held listing(s) taken in past the $bound bound: " +
      late.take(20).map(p => s"${ModelInputGate.described(p.listing.key)} (${p.heldSeconds.round}s)").mkString("; ") +
      (if late.size > 20 then s"; and ${late.size - 20} more" else "")

  /** A listing held pending in a stored row when the worker stopped, as the take-up reads it: the `listing` it is taken
   *  up as, whether its row is `released`, how long it waited when taken in at boot (`bootPromoted`) or past the bound
   *  (`bounded`), and the `hold` to take up again. */
  final case class Resumed(listing: Option[Listing], released: Option[ListingKey], bootPromoted: Option[Double],
                           bounded: Option[Double], hold: Option[Held])
  object Resumed {
    /** A billed listing no row holds: taken up as billed. */
    def untouched(listing: Listing): Resumed = Resumed(Some(listing), None, None, None, None)
  }

  /** `listing`, held in `row`, waiting on `waits` (none once overdue) at `now`: taken in when nothing is awaited, else held
   *  again, the model reading its last ready version. */
  def resumed(listing: Listing, row: PendingListingStore.Pending, waits: Set[Question], hold: Wait, now: Long): Resumed = {
    val late    = hold == Wait.Overdue
    val held    = (now - row.since).max(0L) / 1000.0
    val bounded = Option.when(late)(held)
    if waits.isEmpty then Resumed(Some(listing), Some(listing.key), Option.when(!late)(held), bounded, None)
    else Resumed(row.ready, None, None, bounded, Some(Held(listing.venue, listing, row.ready, waits, row.since)))
  }

  /** The keys of stored rows whose listing is billed no more. */
  def unbilled(rows: Seq[PendingListingStore.Pending], billed: Set[ListingKey]): Seq[ListingKey] = rows.iterator.map(_.key).filterNot(billed).toSeq

  /** One write of the store: rows to put and keys to delete. */
  final case class Write(rows: Seq[PendingListingStore.Pending], gone: Seq[ListingKey]) {
    def isEmpty: Boolean = rows.isEmpty && gone.isEmpty
    def keys: Iterator[ListingKey] = rows.iterator.map(_.key) ++ gone.iterator
  }

  /** The `written` rows and `released` keys, with every key whose last write failed (`unwritten`) written again as the gate
   *  holds it now (`heldOf`): its row, or its release. */
  def write(written: Seq[PendingListingStore.Pending], released: Seq[ListingKey], unwritten: Set[ListingKey],
            heldOf: ListingKey => Option[Held]): Write = {
    val fresh   = written.iterator.map(_.key).toSet ++ released
    val retried = unwritten.iterator.filterNot(fresh).toSeq
    val held    = retried.map(key => key -> heldOf(key))
    Write(written ++ held.flatMap((key, h) => h.map(x => PendingListingStore.Pending(key, x.ready, x.since))),
      released ++ held.collect { case (key, None) => key })
  }

  /** The keys not written after an attempt of `write`: all cleared when it `Went` through, else those of `write` added. */
  def unwrittenAfter(before: Set[ListingKey], write: Write, sent: Sent): Set[ListingKey] =
    if sent == Sent.Went then Set.empty else before ++ write.keys
}
