package services.movies

import models.{Showtime, Source, SourceData, ListingKey, ShowtimesDigest}
/**
 * The showtimes half of the read-split: the rules for taking a film's showtimes OUT of its
 * `movies` document (`stripShowtimes`, `showtimesOf`), putting them BACK from `screenings`
 * on read (`stitch`, `reStitch`), diffing the two sides (`slotOps`, `changedSlots`), and the
 * one write rule the whole-record path follows (`applyFilm`).
 *
 * Kept apart from [[ScreeningsRepository]] because none of this is storage. The trait and
 * its two implementations only store; every rule about WHAT is stored lives here, once, so
 * `MongoMovieRepository`, the in-memory fake, the staging fold and the change stream all
 * read the same one — the drift this prevents is described on [[applyFilm]].
 */
object ScreeningsSplit {
  /** The cinema slots that carry showtimes, keyed by slot wire-key
   *  (`Source.displayName`). Tmdb/Imdb slots never have showtimes, so they're
   *  excluded. Pure — the write paths derive their screenings docs from this. */
  def showtimesOf(data: Map[Source, SourceData]): Map[String, Seq[Showtime]] =
    data.iterator.collect { case (s, sd) if sd.showtimes.nonEmpty => s.displayName -> sd.showtimes }.toMap

  /** [[showtimesOf]] as the `screenings` rows a write lands: each slot's showtimes beside its
   *  listing key, derived from the slot itself ([[ListingKey.ofSource]] — the derivation the
   *  `movie_slots` row at the same key is stamped with). The one place a whole-record write
   *  turns a record into screenings rows. */
  def screeningsOf(data: Map[Source, SourceData]): Map[String, ListedShowtimes] =
    data.iterator.collect { case (s, sd) if sd.showtimes.nonEmpty => s.displayName -> listed(s, sd, sd.showtimes) }.toMap

  private def listed(source: Source, slot: SourceData, showtimes: Seq[Showtime]): ListedShowtimes =
    ListedShowtimes(showtimes, ListingKey.ofSource(source, slot))

  /** Re-inject any slots STRIPPED for the cache (empty showtimes + a digest) from a
   *  film's current screenings — the full-replace delete-vector defense. A whole-record
   *  write from the (stripped) cache would otherwise `showtimesOf`-drop those slots and
   *  `replaceFilm`-delete their screenings; re-stitching keeps them. Slots carrying real
   *  showtimes pass through unchanged. Pure + unit-tested. */
  def reStitch(screenings: ScreeningsRepository, id: String, data: Map[Source, SourceData]): Map[Source, SourceData] =
    reStitchChecked(screenings, id, data).data

  /**
   * A re-stitched record, beside the read that re-stitched it.
   *
   * `stored` is the film's screenings AS STORED — the read `data` was refilled from. It
   * is carried out rather than dropped because the caller's next act is to write those
   * same rows back, and comparing against what is already there is the difference between
   * rewriting every slot of the film and writing nothing. Free: the read has happened
   * either way. Meaningless when `complete` is false — a read that did not see the film
   * cannot say what it holds.
   */
  case class ReStitched(data: Map[Source, SourceData], stored: Map[String, ListedShowtimes], complete: Boolean)

  /**
   * Write one film's showtimes the way `MovieRepository.upsert` must, given the re-stitch that
   * read them. THE RULE LIVES HERE so the Mongo repository and the in-memory one cannot drift:
   * both call this, neither restates it. It drifted once — the fake wrote an unconditional
   * `replaceFilm` while production had grown two guards — which is the failure mode that lets a
   * spec pass against rules production does not follow.
   *
   * Three outcomes, and the middle one is the whole point of the split:
   *  - the re-stitch's READ FAILED: patch each slot individually. `replaceFilm` prunes every row
   *    the payload does not name, and a failed read under-reports the film, so a full replace here
   *    deletes the screenings it could not see.
   *  - the stored rows already equal the payload: write nothing. This is the outer of the two
   *    skip guards (`changedSlots` is the inner one) and it saves `replaceFilm` its own read.
   *  - otherwise replace, handing on the rows already read rather than making it read again.
   */
  def applyFilm(screenings: ScreeningsRepository, filmId: String,
                rows: Map[String, ListedShowtimes], stitch: ReStitched, at: java.time.Instant): WriteOutcome =
    filmApplication(rows, stitch) match {
      case FilmApplication.UpsertEach => upsertEach(screenings, filmId, rows, at)
      case FilmApplication.Replace    => screenings.replaceFilm(filmId, rows, at, Some(stitch.stored))
      case FilmApplication.Landed     => WriteOutcome.Written
    }

  private def upsertEach(screenings: ScreeningsRepository, filmId: String, rows: Map[String, ListedShowtimes], at: java.time.Instant): WriteOutcome =
    WriteOutcome.all(rows.map((slotKey, row) => screenings.upsertSlot(filmId, slotKey, row, at)))

  /** How `rows` reach the store given the stitch read: pure. */
  def filmApplication(rows: Map[String, ListedShowtimes], stitch: ReStitched): FilmApplication =
    if (!stitch.complete) FilmApplication.UpsertEach
    else if (rows != stitch.stored) FilmApplication.Replace
    else FilmApplication.Landed

  /** [[reStitch]] plus whether the screenings read that fed it SAW the film. A
   *  `complete = false` means the stripped slots could not be refilled, so the result
   *  under-reports the film's showtimes and MUST NOT be handed to a full `replaceFilm` —
   *  its delete vector would erase every slot the read failed to return. */
  def reStitchChecked(screenings: ScreeningsRepository, id: String,
                      data: Map[Source, SourceData]): ReStitched = {
    val (scr, complete) = SlotKeyed.rowsOrNone(screenings.findListedForFilmChecked(id))
    ReStitched(reStitched(data, scr), scr, complete)
  }

  /** `data` with each slot stripped of its showtimes (empty, a digest kept) refilled from the film's stored `scr`
   *  rows, by slot key; a slot with none stored refills empty. */
  def reStitched(data: Map[Source, SourceData], scr: Map[String, ListedShowtimes]): Map[Source, SourceData] =
    data.map {
      case (src, sd) if sd.showtimes.isEmpty && sd.showtimesDigest.isDefined =>
        src -> sd.copy(showtimes = scr.get(src.displayName).fold(Seq.empty[Showtime])(_.showtimes))
      case other => other
    }

  /** The per-slot screening writes needed to turn `before`'s showtimes into
   *  `after`'s: `slotKey -> Some(showtimes)` to upsert, `slotKey -> None` to
   *  delete. Only slots whose showtimes actually changed appear — so a
   *  metadata-only change yields an empty map (no screening write) and a
   *  showtimes-only change writes ONLY here. Pure + unit-tested.
   *
   *  A slot whose LISTING KEY moved while its showtimes did not (a page-less venue correcting
   *  its year) is not written here: this record may be stripped, so it may not hold the
   *  showtimes to write. [[writesFor]] carries that key as a restamp instead. */
  def slotOps(before: Map[Source, SourceData], after: Map[Source, SourceData]): Map[String, Option[ListedShowtimes]] =
    (before.keySet ++ after.keySet).iterator.filterNot(s => before.get(s).exists(b => after.get(s).exists(_ eq b))).flatMap { s =>
      val bDigest = before.get(s).map(ShowtimesDigest.slotDigest).getOrElse(ShowtimesDigest.EmptyDigest)
      val aDigest = after.get(s).map(ShowtimesDigest.slotDigest).getOrElse(ShowtimesDigest.EmptyDigest)
      if (aDigest == bDigest) None
      else {
        val a = after.get(s).map(_.showtimes).getOrElse(Seq.empty)
        if (a.nonEmpty) Some(s.displayName -> Some(listed(s, after(s), a)))
        // An empty LIST is not evidence of an empty slot. A record resident in the cache has
        // been through `stripForCache`, which drops every list and keeps only the digest — so
        // "stripped" and "screening nothing" look identical here, and `putIfPresent` (every
        // rating refresh, every per-slot scrape update) hands us exactly those stripped
        // records. Deleting on that basis wipes the film's screenings for a cinema from a
        // record that never carried them.
        //
        // The digest is what tells the two apart. Delete only when it says the slot really is
        // empty — which also covers the slot vanishing from `after` entirely, a genuine
        // removal that must still delete. Otherwise we know the showtimes CHANGED but not
        // what to, so there is nothing this record can write: skip, and let the whole-record
        // path (`upsert`, which re-stitches from `screenings` first) carry the change.
        else if (aDigest == ShowtimesDigest.EmptyDigest) Some(s.displayName -> None)
        else None
      }
    }.toMap

  /**
   * Every `screenings` write a per-slot patch (`MovieRepository.updateIfPresent`) owes: the row
   * writes of [[slotOps]], plus a RESTAMP for each slot whose listing key moved while `slotOps`
   * writes nothing for it — its showtimes unchanged, or changed in a stripped record that cannot
   * say to what.
   *
   * Without the restamp such a row kept its old key for good. `movie_slots` is rewritten on every
   * scrape, but `screenings` only when the showtimes move, and an ordinary re-scrape of a resolved
   * film reaches the store as this patch — the whole-record `upsert`, which does compare keys,
   * runs only when a staging fold completes. So a venue whose source data changed under unchanged
   * showtimes (moved from Filmweb to its own-site scraper, "Flavia de Luce - KNT" becoming "Flavia
   * de Luce"; a client that stopped emitting a trailing ")") left its screenings row filed under a
   * listing its slot no longer names.
   *
   * A restamp carries the key alone, never showtimes, because this record may be stripped. A slot
   * that screens nothing (its digest empty) has no row to restamp and gets none. Pure + unit-tested.
   */
  def writesFor(before: Map[Source, SourceData], after: Map[Source, SourceData]): ScreeningsWrites = {
    val rows = slotOps(before, after)
    val restamps = (for {
      s   <- before.keySet.intersect(after.keySet).iterator
      // The same slot object holds the same listing: a wide film's every unchanged slot keyed twice per write, for nothing.
      if (before(s) ne after(s)) && !rows.contains(s.displayName) && ShowtimesDigest.slotDigest(after(s)) != ShowtimesDigest.EmptyDigest
      key <- ListingKey.ofSource(s, after(s))
      if !ListingKey.ofSource(s, before(s)).contains(key)
    } yield s.displayName -> key).toMap
    ScreeningsWrites(rows, restamps)
  }

  /** Movies-side view of a record's data with every slot's showtimes emptied — they
   *  live in `screenings` now. Used when WRITING `movies` under the read-split, so a
   *  showtime change doesn't rewrite the (fat) film document. */
  def stripShowtimes(data: Map[Source, SourceData]): Map[Source, SourceData] =
    data.view.mapValues(sd => if (sd.showtimes.isEmpty) sd else sd.copy(showtimes = Seq.empty)).toMap

  /** What of a record's slots `movies` stores: stripped of showtimes where the split is on, whole otherwise. */
  def slotsForStorage(split: Boolean)(data: Map[Source, SourceData]): Map[Source, SourceData] =
    if (split) stripShowtimes(data) else data

  /** Re-inject each slot's showtimes from `screenings` (keyed by slot wire-key) when
   *  READING. `screenings` is AUTHORITATIVE: a slot with a screenings doc takes its
   *  showtimes; a slot without one has none. (`movies` no longer stores showtimes —
   *  the one-time embedded→screenings migration is complete.) Pure + unit-tested. */
  def stitch(data: Map[Source, SourceData], screenings: Map[String, Seq[Showtime]]): Map[Source, SourceData] =
    data.map { case (s, sd) =>
      s -> screenings.get(s.displayName).fold(if (sd.showtimes.isEmpty) sd else sd.copy(showtimes = Seq.empty))(st => sd.copy(showtimes = st))
    }

  /** The slots this film's write actually has to make — [[SlotKeyed.changedRows]] at this
   *  collection's payload type. Named here because `changedSlots` is what the write path reads
   *  as; the rule itself is shared with `movie_slots`, which has the identical shape. */
  def changedSlots(stored: Map[String, ListedShowtimes], readComplete: Boolean,
                   incoming: Map[String, ListedShowtimes]): Map[String, ListedShowtimes] =
    SlotKeyed.changedRows(stored, readComplete, incoming)
}

/**
 * One patch's `screenings` writes, from [[ScreeningsSplit.writesFor]]: `rows` to upsert
 * (`Some`) or delete (`None`), and `restamps` — the rows whose listing key alone moves. Applied
 * by [[applyTo]], the one place both movie repositories hand them to the store.
 */
final case class ScreeningsWrites(rows: Map[String, Option[ListedShowtimes]], restamps: Map[String, ListingKey]) {
  def isEmpty: Boolean = rows.isEmpty && restamps.isEmpty

  /** The rows to write, by slot key. */
  def upserts: Seq[(String, ListedShowtimes)] = rows.toSeq.collect { case (slotKey, Some(row)) => slotKey -> row }

  /** The slot keys whose rows go. */
  def deletions: Seq[String] = rows.toSeq.collect { case (slotKey, None) => slotKey }

  def applyTo(screenings: ScreeningsRepository, filmId: String, at: java.time.Instant): Seq[WriteOutcome] =
    upserts.map((slotKey, row) => screenings.upsertSlot(filmId, slotKey, row, at)) ++
      deletions.map(screenings.deleteSlot(filmId, _)) ++
      restamps.toSeq.map((slotKey, key) => screenings.restampSlot(filmId, slotKey, key, at))
}

/** How a film's screenings rows are applied: slot by slot (the read could not see the whole film), replaced whole, or
 *  already there. */
enum FilmApplication {
  case UpsertEach, Replace, Landed
}

object ScreeningsWrites {
  val none: ScreeningsWrites = ScreeningsWrites(Map.empty, Map.empty)
}
