package services.movies

import models.{LeanRecords, MovieRecord, Source, SourceData, ShowtimesDigest}

/** What [[CaffeineMovieCache]] decides about a rating or slot update, over the rows it has read: what the update changes and so
 *  what, narrowed to the sources that moved, the repository is asked to write ([[CacheWrites]] has the rest of the write
 *  decisions). Pure. */
object SlotWrites {

  /** What a rating-style update makes of the resident row: nothing when the updater handed the row back untouched (stripping,
   *  re-indexing and diffing every slot of a row of thousands of venues to find that out was the landing's cost), else the
   *  row to keep resident and the full one to write. A zero rating takes the long way, since `withoutZeroRatings` changes it. */
  def update(current: MovieRecord, updated: MovieRecord, shape: ResidentRecords): Option[(MovieRecord, MovieRecord)] =
    Option.unless((updated eq current) && !ResidentRecords.carriesZeroRating(current)) {
      val full = ResidentRecords.withoutZeroRatings(updated)
      (shape.over(current, full), full)
    }

  /** The write guard by DIGEST, narrowed to the sources that moved: none when the non-showtime fields and every slot's showtime
   *  digest are equal (the common unchanged re-scrape, which skips the repository), else the pair to write. */
  def guarded(prior: MovieRecord, fullAfter: MovieRecord): Option[CacheWrites.Diff] = {
    val moved = ResidentRecords.movedSources(prior, fullAfter)
    Option.unless(LeanRecords.equalAt(fullAfter, prior, moved))(CacheWrites.Diff(LeanRecords.only(prior, moved), LeanRecords.only(fullAfter, moved)))
  }

  /** Whether an update of `sources` can go slot by slot: every one a cinema slot, and a row with no zero rating. */
  def slotwise(sources: Seq[Source], resident: Option[MovieRecord]): Boolean =
    sources.forall(Source.cinemaOf(_).isDefined) && !resident.exists(ResidentRecords.carriesZeroRating)

  /** The slots of `sources` that `slotOf` changes, by the digest of their showtimes. */
  def slotsWritten(current: MovieRecord, sources: Seq[Source])(slotOf: (Source, Option[SourceData]) => SourceData): Map[Source, SourceData] =
    sources.distinct.flatMap { source =>
      val held = current.data.get(source)
      val slot = slotOf(source, held)
      Option.unless(held.exists(ShowtimesDigest.slotLeanEqual(_, slot)))(source -> slot)
    }.toMap

  /** The pair a slot-wise write hands the repository: `prior` and the record with just `written` slots. */
  def slotDiff(prior: MovieRecord, written: Map[Source, SourceData]): CacheWrites.Diff =
    CacheWrites.Diff(prior.copy(data = prior.data.view.filterKeys(written.contains).toMap), prior.copy(data = written))
}
