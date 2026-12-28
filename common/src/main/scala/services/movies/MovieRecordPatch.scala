package services.movies

import tools.LibraryEquality.given

import models.{ImdbId, MovieRecord, Source, SourceData, TmdbAttempt, TmdbId, WikidataId}

/**
 * Field-level diff between two `MovieRecord` snapshots — the minimal set of
 * per-field updates needed to turn `before` into `after`.
 *
 * Used by `MovieRepository.updateIfPresent` to drive a `$set`/`$unset` Mongo
 * update instead of a full-document `replaceOne`. Out-of-band edits to fields
 * the in-memory cache didn't touch then survive a concurrent write — the
 * audit-vs-rating-tick race that produced the wrong Filmweb URLs on
 * production rows.
 *
 * `FieldUpdate` distinguishes:
 *   - `NoChange` — `before == after`; field is omitted from the wire update.
 *   - `Unset`    — `before` was `Some(x)`, `after` is `None`; emit `$unset`.
 *   - `SetTo(v)` — `after` is `Some(v)` and differs from `before`; emit
 *                  `$set` with the new value.
 *
 * The `data` map is diffed per-key; only the source slots that changed
 * land in the wire update.
 */
final case class MovieRecordPatch(
  imdbId:            FieldUpdate[ImdbId]                    = FieldUpdate.NoChange,
  imdbRating:        FieldUpdate[Double]                    = FieldUpdate.NoChange,
  metascore:         FieldUpdate[Int]                       = FieldUpdate.NoChange,
  filmwebUrl:        FieldUpdate[String]                    = FieldUpdate.NoChange,
  filmwebRating:     FieldUpdate[Double]                    = FieldUpdate.NoChange,
  rottenTomatoes:    FieldUpdate[Int]                       = FieldUpdate.NoChange,
  tmdbId:            FieldUpdate[TmdbId]                    = FieldUpdate.NoChange,
  tmdbBasis:         FieldUpdate[String]                    = FieldUpdate.NoChange,
  tmdbTake:          FieldUpdate[models.TmdbTake]           = FieldUpdate.NoChange,
  wikidataId:        FieldUpdate[WikidataId]                = FieldUpdate.NoChange,
  metacriticUrl:     FieldUpdate[String]                    = FieldUpdate.NoChange,
  rottenTomatoesUrl: FieldUpdate[String]                    = FieldUpdate.NoChange,
  searchTitle:       FieldUpdate[String]                    = FieldUpdate.NoChange,
  tmdbAttempt:       FieldUpdate[TmdbAttempt]               = FieldUpdate.NoChange,
  metacriticShellSeenAt: FieldUpdate[java.time.Instant]     = FieldUpdate.NoChange,
  // Whole-map, unlike `data`'s per-key diff: the per-cinema split exists because
  // different venues' scrapes write different slots concurrently, while the retained
  // synopses are rewritten as a set by the prune that owns them. A whole-map update
  // also keeps the field off the dotted `$set` path, which a `Source.displayName`
  // containing '.' ("Helios Ostrów Wlkp.") cannot use — see `InPlaceMovieUpdate.dottedReplaceRecord`.
  retainedSynopses:  FieldUpdate[Map[Source, String]]        = FieldUpdate.NoChange,
  data:              Map[Source, FieldUpdate[SourceData]]   = Map.empty
) {
  /** No effective change — caller can skip the write entirely. */
  def isEmpty: Boolean =
    Seq[FieldUpdate[?]](imdbId, imdbRating, metascore, filmwebUrl, filmwebRating, rottenTomatoes, tmdbId, tmdbBasis,
        tmdbTake, wikidataId, metacriticUrl, rottenTomatoesUrl, searchTitle, tmdbAttempt, metacriticShellSeenAt,
        retainedSynopses)
      .forall(_ == FieldUpdate.NoChange) && data.isEmpty

  /** A field that is never absent in the record (a flag, a map): the update's value, `absent` for an unset, `existing` untouched. */
  private def replaced[A](u: FieldUpdate[A], existing: A, absent: A): A = u match {
    case FieldUpdate.SetTo(v)  => v
    case FieldUpdate.Unset     => absent
    case FieldUpdate.NoChange  => existing
  }

  /** Apply the patch to `current`, returning a new `MovieRecord` with the
   *  changed fields overwritten and everything else preserved. Used by
   *  `InMemoryMovieRepository` to mirror Mongo's `$set`/`$unset` semantics.
   */
  def applyTo(current: MovieRecord): MovieRecord = {
    def merge[A](u: FieldUpdate[A], existing: Option[A]): Option[A] = u match {
      case FieldUpdate.NoChange  => existing
      case FieldUpdate.Unset     => None
      case FieldUpdate.SetTo(v)  => Some(v)
    }
    val mergedData = data.foldLeft(current.data) {
      case (acc, (source, FieldUpdate.SetTo(sd)))  => acc + (source -> sd)
      case (acc, (source, FieldUpdate.Unset))      => acc - source
      case (acc, (_,      FieldUpdate.NoChange))   => acc
    }
    current.copy(
      imdbId            = merge(imdbId,            current.imdbId),
      imdbRating        = merge(imdbRating,        current.imdbRating),
      metascore         = merge(metascore,         current.metascore),
      filmwebUrl        = merge(filmwebUrl,        current.filmwebUrl),
      filmwebRating     = merge(filmwebRating,     current.filmwebRating),
      rottenTomatoes    = merge(rottenTomatoes,    current.rottenTomatoes),
      tmdbId            = merge(tmdbId,            current.tmdbId),
      tmdbBasis         = merge(tmdbBasis,         current.tmdbBasis),
      tmdbTake          = replaced(tmdbTake,        current.tmdbTake,        absent = models.TmdbTake.Decided),
      wikidataId        = merge(wikidataId,        current.wikidataId),
      metacriticUrl     = merge(metacriticUrl,     current.metacriticUrl),
      rottenTomatoesUrl = merge(rottenTomatoesUrl, current.rottenTomatoesUrl),
      searchTitle       = merge(searchTitle,       current.searchTitle),
      tmdbAttempt       = merge(tmdbAttempt,       current.tmdbAttempt),
      metacriticShellSeenAt = merge(metacriticShellSeenAt, current.metacriticShellSeenAt),
      retainedSynopses  = replaced(retainedSynopses, current.retainedSynopses, absent = Map.empty),
      data              = mergedData
    )
  }
}

object MovieRecordPatch {

  /** Compute the minimal patch that turns `before` into `after`. */
  def diff(before: MovieRecord, after: MovieRecord): MovieRecordPatch =
    MovieRecordPatch(
      imdbId            = diffOpt(before.imdbId,            after.imdbId),
      imdbRating        = diffOpt(before.imdbRating,        after.imdbRating),
      metascore         = diffOpt(before.metascore,         after.metascore),
      filmwebUrl        = diffOpt(before.filmwebUrl,        after.filmwebUrl),
      filmwebRating     = diffOpt(before.filmwebRating,     after.filmwebRating),
      rottenTomatoes    = diffOpt(before.rottenTomatoes,    after.rottenTomatoes),
      tmdbId            = diffOpt(before.tmdbId,            after.tmdbId),
      tmdbBasis         = diffOpt(before.tmdbBasis,         after.tmdbBasis),
      tmdbTake          = diffTake(before.tmdbTake,          after.tmdbTake),
      wikidataId        = diffOpt(before.wikidataId,        after.wikidataId),
      metacriticUrl     = diffOpt(before.metacriticUrl,     after.metacriticUrl),
      rottenTomatoesUrl = diffOpt(before.rottenTomatoesUrl, after.rottenTomatoesUrl),
      searchTitle       = diffOpt(before.searchTitle,       after.searchTitle),
      tmdbAttempt       = diffOpt(before.tmdbAttempt,       after.tmdbAttempt),
      metacriticShellSeenAt = diffOpt(before.metacriticShellSeenAt, after.metacriticShellSeenAt),
      retainedSynopses  = diffMap(before.retainedSynopses,  after.retainedSynopses),
      data              = diffData(before.data, after.data)
    )

  /** An empty map is the field's ABSENCE (`fromDomain` omits it), so clearing it is an
   *  `$unset` rather than a `$set {}` — the same shape a whole-document write leaves. */
  private def diffMap(before: Map[Source, String], after: Map[Source, String]): FieldUpdate[Map[Source, String]] =
    if before == after then FieldUpdate.NoChange
    else if after.isEmpty then FieldUpdate.Unset
    else FieldUpdate.SetTo(after)

  /** A decided take's absence is its flag's (`fromDomain` omits it), so deciding it is an `$unset`, like [[diffMap]]'s empty map. */
  private def diffTake(before: models.TmdbTake, after: models.TmdbTake): FieldUpdate[models.TmdbTake] =
    if before == after then FieldUpdate.NoChange
    else if after == models.TmdbTake.Provisional then FieldUpdate.SetTo(after)
    else FieldUpdate.Unset

  private def diffOpt[A](before: Option[A], after: Option[A])(using CanEqual[A, A]): FieldUpdate[A] =
    if before == after then FieldUpdate.NoChange
    else after match {
      case Some(v) => FieldUpdate.SetTo(v)
      case None    => FieldUpdate.Unset
    }

  private def diffData(
    before: Map[Source, SourceData],
    after:  Map[Source, SourceData]
  ): Map[Source, FieldUpdate[SourceData]] =
    (before.keySet ++ after.keySet).flatMap { source =>
      (before.get(source), after.get(source)) match {
        case (Some(b), Some(a)) if (b eq a) || b == a => None
        case (Some(_), Some(a))           => Some(source -> FieldUpdate.SetTo(a))
        case (None,    Some(a))           => Some(source -> FieldUpdate.SetTo(a))
        case (Some(_), None)              => Some(source -> FieldUpdate.Unset)
        case (None,    None)              => None
      }
    }.toMap
}

enum FieldUpdate[+A] derives CanEqual:
  case NoChange
  case Unset
  case SetTo(value: A)
