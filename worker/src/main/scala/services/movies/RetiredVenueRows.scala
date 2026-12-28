package services.movies

import java.time.Instant

import scala.concurrent.duration.*

import play.api.Logger

/**
 * What one sweep of retired-venue rows removed: rows per side collection, and the rows
 * removed per retired venue name. See [[RetiredVenueRows.sweep]].
 */
final case class RetiredVenueRows(screenings: Long, slots: Long, venues: Map[String, Long]) {
  def rows: Long = screenings + slots
}

/**
 * Removing side-collection rows (`screenings`, `movie_slots`) filed under a venue the
 * country's roster no longer lists.
 *
 * Why the rows exist: dropping a cinema from the roster stops it being scraped, and the
 * read path already ignores its rows (`SlotsRepository.stitch` drops a wire key that no
 * longer names a `Source`), but nothing ever DELETES them. Neither existing sweep can:
 * [[StrandedSideRows]] convicts a row by its FILM (no `movies` document) or its missing
 * slot twin, and the film here is alive — it just has a venue slot that points nowhere.
 * `UnscreenedCleanup` acts on whole films whose cinemas are all gone. So after "Kino
 * Etiuda OBK" left the roster (39e04cdd2) prod PL kept 3 films and 8 future showtimes
 * under it indefinitely, counted by every corpus-side census that reads the side
 * collections raw.
 *
 * The rule, and what each step refuses:
 *
 *  1. The roster is the database's OWN country's venues ([[VenueRoster.venuesOf]]) — each country
 *     has its own database, claimed at boot by `DatabaseOwner`, so a foreign venue's row
 *     in it is as unservable as a retired one. Plus every `Source` that is not a physical
 *     venue (the chain-detail slots, TMDB/IMDb/Filmweb), which sit in no city at all.
 *  2. A row's venue is the `cinema.displayName` half of its slot key — everything before
 *     the `␟` in `"<cinema>␟<titleKey>"`, or the whole key for a legacy bare-cinema slot.
 *     Compared by EQUALITY, never prefix: "Kino Etiuda OBK" is retired while "Kino Etiuda"
 *     is live, and a `startsWith` would read one as the other.
 *  3. An EMPTY roster removes nothing — that is a roster that failed to load, not a
 *     country with no cinemas.
 *  4. A roster that would retire more than [[MaxRetiredShare]] of the venues the store
 *     holds removes nothing either: a half-loaded data-driven roster (`GermanRoster`,
 *     `UsRoster`, `SpanishRoster` read resource files) or a mis-wired country would
 *     otherwise convict most of a live corpus. Real removals are a handful of venues at a
 *     time; a bulk one can be split across deploys.
 *  5. A store whose id read failed stops the WHOLE sweep — "could not read the ids" is not
 *     "no ids", and sweeping the other store alone would judge rule 6 without the missing
 *     twin's stamp and could split a pair.
 *  6. A row written within the last [[Grace]] (24h, longer than any rollout) is left alone
 *     even when its venue is off the roster. During a rolling deploy the OLD pod's roster
 *     lacks a venue the NEW pod has just added and is already writing; its sweep must not
 *     delete those rows. A genuinely retired venue is never scraped again, so its rows only
 *     age and are swept on the first tick after the grace runs out. The grace is judged on
 *     the FRESHER of a row's `screenings` / `movie_slots` twins, so a sweep never deletes one
 *     twin and leaves the other.
 *
 * Idempotent: once a venue's rows are gone a second sweep finds nothing, and no retired
 * venue is scraped, so nothing writes them back.
 */
object RetiredVenueRows {

  val none: RetiredVenueRows = RetiredVenueRows(0, 0, Map.empty)

  /** How long a row must have gone unwritten before a retired venue's row may be swept. */
  val Grace: FiniteDuration = 24.hours

  /** The largest share of stored venues one sweep may retire before it refuses outright. */
  val MaxRetiredShare: Double = 0.2

  private val logger = Logger(getClass)

  /** The venue a side-collection row is filed under, from its composite `_id`. */
  def venueOf(rowId: SideRowId): String =
    VenueRoster.venueOf(SlotKeyed.slotKeyOf(rowId))

  /** What a sweep does with the row ids the two stores answered: nothing, a refusal (logged), or these rows deleted. */
  enum Plan {
    case Nothing
    case EmptyRoster
    case Unreadable
    case Refused(retired: Set[String], stored: Int)
    case Delete(screeningRows: Set[SideRowId], slotRows: Set[SideRowId])
  }

  /** PURE: which rows of the two stores' `(row id -> last write)` — None for a store whose read failed — a retired
   *  venue may be swept from, by rules 3 to 6 of the class doc. */
  def plan(screeningIds: Option[Map[SideRowId, Instant]], slotIds: Option[Map[SideRowId, Instant]], roster: Set[String],
           cutoff: Instant): Plan =
    (screeningIds, slotIds) match {
      case _ if roster.isEmpty             => Plan.EmptyRoster
      case (Some(screenings), Some(slots)) => planRead(screenings, slots, roster, cutoff)
      case _                               => Plan.Unreadable
    }

  private def planRead(screeningIds: Map[SideRowId, Instant], slotIds: Map[SideRowId, Instant], roster: Set[String],
                       cutoff: Instant): Plan = {
    val stored  = (screeningIds.keySet ++ slotIds.keySet).map(venueOf)
    val retired = stored -- roster
    // A row is as fresh as its freshest twin: `screenings` and `movie_slots` share row ids, and
    // judging each store's stamp alone split pairs (prod US 2026-09-23: 8 slot rows swept, their
    // recently rewritten screenings twins left twinless with 200 future showtimes).
    val freshest = (screeningIds.toSeq ++ slotIds.toSeq).groupMapReduce(_._1)(_._2)((a, b) => if a.isAfter(b) then a else b)
    def sweepable(id: SideRowId): Boolean = retired(venueOf(id)) && freshest(id).isBefore(cutoff)
    if retired.isEmpty then Plan.Nothing
    else if retired.size > stored.size * MaxRetiredShare then Plan.Refused(retired, stored.size)
    else Plan.Delete(screeningIds.keySet.filter(sweepable), slotIds.keySet.filter(sweepable))
  }

  /** Read both stores' row stamps, [[plan]], and carry the plan out. */
  def sweep(screenings: Option[SlotKeyedRows], slots: Option[SlotKeyedRows], roster: Set[String],
            now: Instant, grace: FiniteDuration = Grace): RetiredVenueRows = {
    val screeningStamps = stampsOf(screenings, "screenings")
    val slotStamps      = stampsOf(slots, "movie_slots")
    plan(screeningStamps, slotStamps, roster, now.minusMillis(grace.toMillis)) match {
      case Plan.Delete(screeningRows, slotRows) => deleteRows(screenings, slots, screeningRows, slotRows)
      case Plan.Refused(retired, stored)        => warned(refusal(retired, stored))
      case Plan.EmptyRoster                     => warned("the roster is EMPTY — refusing to treat any venue as retired.")
      case Plan.Unreadable | Plan.Nothing       => none   // an unread store was logged by its read
    }
  }

  private def warned(message: String): RetiredVenueRows = {
    logger.warn(s"Retired-venue rows: $message")
    none
  }

  /** Why a sweep that would retire `retired` of the `stored` venues refuses. */
  private def refusal(retired: Set[String], stored: Int): String =
    s"the roster would retire ${retired.size} of the $stored venue(s) the side collections hold " +
      s"(over ${(MaxRetiredShare * 100).round}%) — refusing, a roster that short is more likely half-loaded than " +
      s"pruned. Venues: ${retired.toSeq.sorted.take(20).mkString(", ")}"

  /** Delete `screeningRows` and `slotRows` from their stores, and audit what went. */
  private def deleteRows(screenings: Option[SlotKeyedRows], slots: Option[SlotKeyedRows],
                         screeningRows: Set[SideRowId], slotRows: Set[SideRowId]): RetiredVenueRows = {
    val screeningsDeleted = deleteFrom(screenings, screeningRows)
    val slotsDeleted      = deleteFrom(slots, slotRows)
    val perVenue          = (screeningRows.toSeq ++ slotRows.toSeq).groupMapReduce(venueOf)(_ => 1L)(_ + _)
    val removed           = RetiredVenueRows(screeningsDeleted, slotsDeleted, perVenue)
    if removed.rows == 0 then none
    else {
      RemovalAudit.retiredVenueRowsRemoved("side-rows.retiredVenues", removed.screenings, removed.slots, removed.venues)
      removed
    }
  }

  private def deleteFrom(store: Option[SlotKeyedRows], rows: Set[SideRowId]): Long =
    store.filter(_ => rows.nonEmpty).fold(0L)(_.deleteRows(rows))

  /** A store's row ids with their last write — empty when the store is not wired — or None
   *  when its read failed (logged). */
  private def stampsOf(store: Option[SlotKeyedRows], label: String): Option[Map[SideRowId, Instant]] =
    store.fold(Option(Map.empty[SideRowId, Instant])) { s =>
      val read = s.rowWrittenAtChecked().answered
      if read.isEmpty then logger.warn(s"Retired-venue rows: the $label row ids could not be read — removing no row from either collection.")
      read
    }
}
