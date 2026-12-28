package services.identity

import models.{Cinema, CinemaShowing, FilmId, LeanRecords, ListingKey, MovieRecord, ShowtimesDigest, Source, SourceData}
import services.titles.TitleNormalizer

import FilmPlans.{Planned, VenueGroup}
import VenueSlotSource.RowBatch

// A film's VENUE SLOTS, built twice over: LEAN while drafting ([[LeanVenueSlots]]: no showtimes, only their digest and
// starts, enough to compare and guard by) and in FULL at write time, only where a lean slot differs from the stored one
// ([[FullVenueSlots]]). Both build from a venue's rows through the one [[VenueSlotSource]], a batch of venues at a time.

/** The LEAN venue slots of one draft ([[ScopeDrafting]]): each venue's from the memo when nothing it is built from
 *  moved, else built from the venue's rows, read a batch of venues at a time and let go. Built per draft: what it holds
 *  is that draft's. `previousOf`: the films the scope's listings were on, whose stored slots a restarted worker's memo
 *  reuses. */
private[identity] final class LeanVenueSlots(index: ProjectionIndex, previousOf: Map[ListingKey, StoredFilmRef],
                                              normalizer: TitleNormalizer, slotSource: VenueSlotSource, memo: VenueSlotMemo) {
  import index.storedById

  // Each stored film's venue slots by venue, worked out once per film, not once per venue of every film it lends a
  // listing to — a US film showing at hundreds of venues was scanned whole for each of them.
  private val slotsByFilm = scala.collection.mutable.HashMap.empty[FilmId, Map[Cinema, Seq[(Source, SourceData)]]]
  private def slotsByVenueOf(id: FilmId): Map[Cinema, Seq[(Source, SourceData)]] = slotsByFilm.getOrElseUpdate(id,
    storedById.get(id).fold(Map.empty[Cinema, Seq[(Source, SourceData)]])(stored => VenueSlots.byVenue(stored.record)))

  private val venueSlots = scala.collection.mutable.HashMap.empty[VenueSlotMemo.Key, Seq[(Source, SourceData)]]

  /** The lean slots of the venue group under `key`, once [[buildAll]] has put them in. */
  def apply(key: VenueSlotMemo.Key): Seq[(Source, SourceData)] = venueSlots(key)

  // The slots the stored film of a group's listings holds at its venue: what a restarted worker's memo reuses
  // when they are recorded as built from the group's key.
  private def storedAt(group: VenueGroup): Option[Seq[(Source, SourceData)]] =
    group.rows.flatMap(r => previousOf.get(r.listing.key)).map(_.id).distinct match {
      case Seq(id) => storedById.get(id).map(_ => slotsByVenueOf(id).getOrElse(group.cinema, Nil))
      case _ => None
    }

  /** Every planned venue's lean slots: a kept venue's as kept, a worked-out one's from the memo, else built from its
   *  venue's rows, read a batch of venues at a time. */
  def buildAll(planned: Seq[Planned]): Unit = {
    val kept   = planned.flatMap(_.groups.collect { case (_, Left(venue)) => venue })
    val worked = planned.flatMap(_.groups.collect { case (_, Right((group, _, _))) => group })
    kept.foreach(venue => venueSlots(venue.memoKey) = venue.lean)
    val pending = worked.filter(group =>
      memo.lookup(group.key, storedAt(group)).fold(true) { lean => venueSlots(group.key) = lean; false })
    pending.groupBy(_.cinema).toSeq.sortBy(_._1.displayName).grouped(RowBatch).foreach(buildBatch)
  }

  /** One batch of venues: their rows and pages read, every group's lean slots built from them, then kept — here and in
   *  the memo. */
  private def buildBatch(batch: Seq[(Cinema, Seq[VenueGroup])]): Unit = {
    val fetched = slotSource.rowsOf(batch.map(_._1).toSet)
    val built   = batch.flatMap { case (cinema, groups) => groups.map(buildLean(cinema, _, fetched.getOrElse(cinema, VenueSlots.VenueRows.empty))) }
    built.foreach { case (group, lean, keep) =>
      venueSlots(group.key) = lean
      memo.store(group.key, lean, keep, writtenAs = Some(group.counter))
    }
  }

  /** `group`'s lean slots at `cinema` from the venue's rows and pages (`venue`), and whether they may be kept under its key:
   *  `venue` holds exactly the rows its listings were read from. Over the whole index: a slot's prior is its
   *  representative listing's film's, whichever of the venue's listings that is. */
  private def buildLean(cinema: Cinema, group: VenueGroup, venue: VenueSlots.VenueRows): (VenueGroup, Seq[(Source, SourceData)], Boolean) =
    (group, slotSource.build(index, cinema, group.rows.map(_.listing.key), venue).map { case (source, slot) => source -> ShowtimesDigest.stripSlot(slot) },
      VenueSlots.readAsListed(cinema, group.rows, venue, normalizer))
}

/** The FULL venue slots a projection writes: its drafted films' lean slots, built in full where they differ. */
object FullVenueSlots {
  /** `films` as they are written over the films stored before (`stored`). Every drafted slot is LEAN (no showtimes,
   *  only their digest and starts — enough to compare and guard by); a venue whose lean slot differs from the stored
   *  one is built in full from its rows, read a batch of venues at a time. One that matches a stored slot kept
   *  stripped is written lean — the write re-stitches a stripped slot from the stored screenings, which are its
   *  own — so a film at hundreds of venues that changed at one rebuilds that one. Each venue's slots are built over the
   *  `index` the `draft` was drafted over, from the listings it put there ([[ProjectionDraft.venues]]). */
  def complete(films: Seq[ProjectedFilm], draft: ProjectionDraft, stored: FilmId => Option[MovieRecord],
               index: ProjectionIndex, slotSource: VenueSlotSource): Seq[ProjectedFilm] = {
    val venues = draft.venues
    val wanted = films.map { film =>
      // Of a film whose untouched slots are the ones written last ([[ProjectedFilm.touched]]), only the touched can differ.
      val slots = film.touched.fold(film.record.data.iterator)(_.iterator.flatMap(s => film.record.data.get(s).map(s -> _)))
      film -> slots.collect {
        case (showing: CinemaShowing, slot) if slot.isStripped && !stored(film.id).flatMap(_.data.get(showing))
          .exists(held => held.isStripped && LeanRecords.slotsEqual(slot, held)) => showing.cinema
      }.toSet
    }
    val built = scala.collection.mutable.HashMap.empty[(Long, Cinema), Seq[(Source, SourceData)]]
    // Each venue's films that differ there, so a batch of venues visits only those, each venue's rows grouped once. Never
    // a set of the films: a film hashes its whole record, a wide release's thousands of slots.
    val filmsAt = wanted.flatMap { case (film, differing) => differing.iterator.map(_ -> film) }.groupMap(_._1)(_._2)
    filmsAt.keys.toSeq.sortBy(_.displayName).grouped(VenueSlotSource.RowBatch).foreach { batch =>
      val rows = slotSource.rowsOf(batch.toSet)
      batch.foreach { cinema =>
        val venue = rows.getOrElse(cinema, VenueSlots.VenueRows.empty)
        filmsAt(cinema).foreach { film =>
          built((film.counter, cinema)) = slotSource.build(index, cinema, venues.getOrElse(film.counter, Map.empty).getOrElse(cinema, Nil), venue)
        }
      }
    }
    wanted.map { case (film, differing) =>
      if differing.isEmpty then film
      else film.copy(record = film.record.copy(data = film.record.data ++ differing.toSeq.flatMap(cinema => built((film.counter, cinema)))))
    }
  }
}
