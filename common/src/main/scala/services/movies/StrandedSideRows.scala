package services.movies

import models.FilmId

import play.api.Logger

/**
 * What one sweep of the side collections removed: rows per collection, and the distinct
 * film ids they were filed under. See [[StrandedSideRows.sweep]].
 */
final case class StrandedSideRows(screenings: Long, slots: Long, filmIds: Set[FilmId], twinless: Long = 0) {
  def rows: Long = screenings + slots + twinless
}

/**
 * Removing side-collection rows (`screenings`, `movie_slots`) whose film no longer has a
 * `movies` document — one rule shared by [[MongoMovieRepository]] and the in-memory fake,
 * above the trait seam: deciding what is stranded is business logic, and a fake that decided it differently would let the
 * cleanup's specs pass against a rule production does not follow.
 *
 * Why the rows exist at all: every delete now carries a film's side rows with it (`delete`
 * cascades), but the deletes and merges from before that did not, and they never expire on their own. Measured on 2026-09-07: UK held 376
 * `screenings` rows under 18 film ids with no document (169 of them with FUTURE showtimes,
 * `startrekivthevoyagehome40thann|1986` last written 07-28), DE 29. The worker's
 * served-films census counted every one of them as a film it serves, the web could serve
 * none, and the invariant that side rows ⊆ live
 * ids did not hold in the store.
 *
 * The rule, and what each step refuses:
 *
 *  1. Read the side collections' DISTINCT film ids first — a `$group`, never the rows.
 *     A store whose read failed is skipped entirely: its emptiness is "could not tell",
 *     not "nothing there", and nothing is deleted on its behalf.
 *  2. Then read the live `_id` set. It must be COMPLETE — a scan that stopped short would
 *     convict every film past the page it died on, which is the shape that has already
 *     cost this repository a 129-film outage. Incomplete ⇒ nothing is deleted.
 *  3. An EMPTY live set is refused too. A corpus with no documents is not something a
 *     cleanup should draw conclusions from (see `BackfillReadModel`, 2026-08-10: a
 *     prune on an empty read wiped live screenings); an empty `movies` collection has
 *     nothing that can serve the side rows anyway, so leaving them costs nothing.
 *  4. Stranded = side ids − live ids; delete per store with one `$in`.
 *  5. Then the TWINS: a `screenings` row is one slot's showtimes, and the projection
 *     stitches showtimes onto the slot map, so a screenings row whose `movie_slots` twin
 *     (same `_id`) is gone projects nothing and only inflates the census — UK carried 63
 *     such rows with future showtimes on 2026-09-07, PL 33, none younger than a week.
 *     Screenings ids are read BEFORE slot ids for the same reason as step 1: a slot
 *     written after its screenings row must be ABSENT from a later read to convict.
 *
 * The order of 1 and 2 is load-bearing. `upsert` writes a NEW film's slots before its
 * `movies` document, so a sweep that read the corpus first could see the slots land after
 * a scan that (correctly) did not contain the film, and delete them from under a document
 * written milliseconds later. Reading the side ids first means a film is only stranded if
 * its rows existed BEFORE a corpus scan that still did not find it — a write straddling
 * the whole scan, not a normal upsert.
 */
object StrandedSideRows {

  val none: StrandedSideRows = StrandedSideRows(0, 0, Set.empty, 0)

  private val logger = Logger(getClass)

  /** `liveIds` is the complete set of `movies` `_id`s, or `None` when the scan did not
   *  finish. A repository with neither side collection wired passes `None` for both
   *  stores and gets [[none]] back without scanning. */
  def sweep(
    screenings: Option[SlotKeyedRows],
    slots:      Option[SlotKeyedRows],
    liveIds:    () => Option[Set[FilmId]]
  ): StrandedSideRows = {
    val sides = SideFilms(filmIdsOf(screenings).answered, filmIdsOf(slots).answered)
    val stranded = StrandedJudgement.scan(sides) match {
      case StrandedJudgement.Scan.Unreadable =>
        logger.warn("Stranded side rows: neither side collection could be read — nothing removed.")
        none
      case StrandedJudgement.Scan.NoSideRows => none   // no side rows at all; not worth a corpus scan
      case StrandedJudgement.Scan.Needed     => strandedFilms(screenings, slots, sides, liveIds())
    }
    stranded.copy(twinless = twinlessScreenings(screenings, slots))
  }

  /** Step 5: `screenings` rows with no `movie_slots` twin. Both stores must be wired and
   *  both id reads must have succeeded; an unreadable slot store would convict every row. */
  private def twinlessScreenings(screenings: Option[SlotKeyedRows], slots: Option[SlotKeyedRows]): Long =
    screenings.zip(slots).fold(0L)((s, sl) => removeTwinless(s, sl))

  private def removeTwinless(screenings: SlotKeyedRows, slots: SlotKeyedRows): Long = {
    val screeningIds = screenings.rowIdsChecked()
    val slotIds      = slots.rowIdsChecked()
    StrandedJudgement.twinless(screeningIds.answered, slotIds.answered) match {
      case StrandedJudgement.Twins.Unreadable =>
        logger.warn("Stranded side rows: a side collection's row ids could not be read — no twinless row removed.")
        0L
      case StrandedJudgement.Twins.Intact => 0L
      case StrandedJudgement.Twins.Gone(twinless) => deleteTwinless(screenings, twinless)
    }
  }

  private def deleteTwinless(screenings: SlotKeyedRows, twinless: Set[SideRowId]): Long = {
    val deleted = screenings.deleteRows(twinless)
    val films   = twinless.map(SlotKeyed.filmIdOf)
    logger.info(s"Stranded side rows: removed $deleted screenings row(s) whose movie_slots twin is gone (${films.size} film(s)).")
    RemovalAudit.twinlessScreeningsRemoved("movies.deleteStrandedSideRows", deleted, films)
    deleted
  }

  private def strandedFilms(screenings: Option[SlotKeyedRows], slots: Option[SlotKeyedRows], sides: SideFilms,
                             live: Option[Set[FilmId]]): StrandedSideRows = {
    val candidates = sides.candidates
    StrandedJudgement.judge(candidates, live) match {
      case StrandedJudgement.Verdict.Incomplete =>
        logger.warn(s"Stranded side rows: the movies scan was INCOMPLETE — refusing to treat any of the ${candidates.size} film(s) with side rows as stranded.")
        none
      case StrandedJudgement.Verdict.Empty =>
        logger.warn(s"Stranded side rows: the movies collection read as EMPTY — refusing to treat the ${candidates.size} film(s) with side rows as stranded.")
        none
      case StrandedJudgement.Verdict.AllLive =>
        logger.info(s"Stranded side rows: none — every one of the ${candidates.size} film(s) with side rows is live.")
        none
      case StrandedJudgement.Verdict.Stranded(stranded) => deleteStranded(screenings, slots, sides, stranded)
    }
  }

  private def deleteStranded(screenings: Option[SlotKeyedRows], slots: Option[SlotKeyedRows], sides: SideFilms,
                             stranded: Set[FilmId]): StrandedSideRows = {
    val screeningsDeleted = deleteFrom(screenings, stranded & sides.screenings.getOrElse(Set.empty))
    val slotsDeleted      = deleteFrom(slots, stranded & sides.slots.getOrElse(Set.empty))
    logger.info(s"Stranded side rows: removed $screeningsDeleted screenings row(s) and $slotsDeleted movie_slots " +
      s"row(s) filed under ${stranded.size} film id(s) with no movies document.")
    RemovalAudit.strandedSideRowsRemoved("movies.deleteStrandedSideRows", screeningsDeleted, slotsDeleted, stranded)
    StrandedSideRows(screeningsDeleted, slotsDeleted, stranded)
  }

  private def filmIdsOf(store: Option[SlotKeyedRows]): tools.ReadOutcome[Set[FilmId]] =
    store.fold[tools.ReadOutcome[Set[FilmId]]](tools.ReadOutcome.Answered(Set.empty))(_.filmIdsChecked())

  /** A side collection that could not be read (its film ids are `None` in [[SideFilms]]) has none of `stranded` in
   *  `filmIds`, so nothing is deleted from it. */
  private def deleteFrom(store: Option[SlotKeyedRows], filmIds: Set[FilmId]): Long =
    if filmIds.nonEmpty then store.fold(0L)(_.deleteFilms(filmIds)) else 0L
}

/** The film ids each side collection holds: `None` when its read failed (a store not wired holds none). */
private[movies] final case class SideFilms(screenings: Option[Set[FilmId]], slots: Option[Set[FilmId]]) {
  def candidates: Set[FilmId] = screenings.getOrElse(Set.empty) ++ slots.getOrElse(Set.empty)
}

/** The decisions of [[StrandedSideRows.sweep]], over values already read: whether a corpus scan is worth making, and
 *  which films the live ids convict. Pure. */
private[movies] object StrandedJudgement {

  enum Scan {
    /** Neither side read: nothing is deleted on behalf of an unreadable store. */
    case Unreadable
    case NoSideRows
    case Needed
  }

  enum Verdict {
    /** The corpus scan stopped short: it would convict every film past the page it died on. */
    case Incomplete
    /** A corpus with no documents is nothing to draw conclusions from. */
    case Empty
    case AllLive
    case Stranded(filmIds: Set[FilmId])
  }

  enum Twins {
    /** A side collection's row ids could not be read: an unreadable slot store would convict every row. */
    case Unreadable
    case Intact
    case Gone(rowIds: Set[SideRowId])
  }

  /** The `screenings` rows whose `movie_slots` twin (same `_id`) is gone, from both stores' row ids (None: not read). */
  def twinless(screeningIds: Option[Set[SideRowId]], slotIds: Option[Set[SideRowId]]): Twins =
    screeningIds.zip(slotIds).fold[Twins](Twins.Unreadable) { (screening, slot) =>
      val gone = screening -- slot
      if gone.isEmpty then Twins.Intact else Twins.Gone(gone)
    }

  def scan(sides: SideFilms): Scan =
    if sides.screenings.isEmpty && sides.slots.isEmpty then Scan.Unreadable
    else if sides.candidates.isEmpty then Scan.NoSideRows
    else Scan.Needed

  def judge(candidates: Set[FilmId], live: Option[Set[FilmId]]): Verdict = live match {
    case None                      => Verdict.Incomplete
    case Some(ids) if ids.isEmpty  => Verdict.Empty
    case Some(ids)                 =>
      val stranded = candidates -- ids
      if stranded.isEmpty then Verdict.AllLive else Verdict.Stranded(stranded)
  }
}
