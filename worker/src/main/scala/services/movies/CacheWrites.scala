package services.movies

import models.{FilmId, LeanRecords, MovieRecord, Source, SourceData, ShowtimesDigest}

/** What [[CaffeineMovieCache]] decides about a write, over the rows it has read: whether another film holds the key, whether a
 *  failed write takes the cache back, whether a projected change can go as a patch, what a rating or slot update changes and
 *  so what, narrowed to the sources that moved, the repository is asked to write. Each answer is a value; the locks, Caffeine's
 *  compute and the writes that carry them out are [[CaffeineMovieCache]]'s and [[ResidentWrites]]'. Pure. */
object CacheWrites {

  /** The film that holds the key a write of `id` is aimed at, when it is another. */
  def heldByAnother(holder: Option[FilmId], id: FilmId): Option[FilmId] = holder.filter(_ != id)

  /** A write that FAILED, or that `movies` DECLINED because another document holds the key or tmdbId, leaves the cache as it was
   *  before it. */
  def restoresCache(outcome: WriteOutcome): Boolean = outcome.failed || outcome == WriteOutcome.IdentityHeld

  /** Only over the production storage split (showtimes held apart from slots: a store holding them inline compares slots
   *  showtime-blind, so a patch would not see a slot whose showtimes alone moved), and never a film changing TMDB id: that
   *  write's order against the other films' is the unique index's, which the whole write is ordered by. */
  def patchable(hasScreenings: Boolean, hasSlots: Boolean, before: MovieRecord, after: MovieRecord): Boolean =
    hasScreenings && hasSlots && before.tmdbId == after.tmdbId

  /** A before and after pair the repository diffs. */
  final case class Diff(before: MovieRecord, after: MovieRecord)

  /** The two records narrowed to `only`'s sources when given, as every diff the repository makes is per source. */
  def diffOf(before: MovieRecord, after: MovieRecord, only: Option[Set[Source]]): Diff =
    Diff(only.fold(before)(LeanRecords.only(before, _)), only.fold(after)(LeanRecords.only(after, _)))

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
  def guarded(prior: MovieRecord, fullAfter: MovieRecord): Option[Diff] = {
    val moved = ResidentRecords.movedSources(prior, fullAfter)
    Option.unless(LeanRecords.equalAt(fullAfter, prior, moved))(Diff(LeanRecords.only(prior, moved), LeanRecords.only(fullAfter, moved)))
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
  def slotDiff(prior: MovieRecord, written: Map[Source, SourceData]): Diff =
    Diff(prior.copy(data = prior.data.view.filterKeys(written.contains).toMap), prior.copy(data = written))
}
