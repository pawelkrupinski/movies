package services.movies

import models.{FilmId, StoredMovieRecord}
import models.{Showtime, Source, SourceData}
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

/** How [[MongoMovieRepository]] makes a stored `movies` row whole again: its slots from
 *  `movie_slots` and its showtimes from `screenings`, each side collection when it is wired.
 *  Logs under the repository's own logger, so the lines read as they always have. */
final class MovieSideStitch(
  screenings: Option[ScreeningsRepository],
  slots:      Option[SlotsRepository],
  normalizer: TitleNormalizer,
  logger:     play.api.Logger
) {

  /** Re-inject a stored row's showtimes from `screenings` (its authority under the
   *  split), given that film's `slotKey -> showtimes` map. No-op without a split. */
  def row(r: StoredMovieRecord, scr: Map[String, Seq[Showtime]], storedSlots: Map[String, SourceData])(using LatestTitleYear): StoredMovieRecord = {
    val withSlots = slotsInto(r, storedSlots)
    if screenings.isEmpty then withSlots
    else withSlots.copy(record = withSlots.record.copy(
      data = ScreeningsSplit.stitch(withSlots.record.data, scr)))
  }

  /** The film's slots at `cinemas` as a whole-film read stitches them (see [[VenueSlots]]) —
   *  reading only those venues' `movie_slots` and `screenings` rows. None when either read fails,
   *  when a slot key names no known per-title venue slot, or when a `screenings` row has no slot
   *  row beside it (a whole-film read would take that slot from the `movies` document, which this
   *  does not read): the caller then reads the whole film. */
  def readVenues(filmId: FilmId, cinemas: Set[models.Cinema]): Option[VenueSlots] = {
    val names = cinemas.map(_.displayName)
    for
      sl           <- slots
      sc           <- screenings
      slotRows     <- sl.findAtCinemasChecked(filmId, names).answered
      showtimeRows <- sc.findAtCinemasChecked(filmId, names).answered
      _             = reportUncovered(filmId, showtimeRows.keySet, slotRows.keySet)
      venueSlots   <- MovieSideStitch.venueSlots(filmId, cinemas, slotRows, showtimeRows)
    yield venueSlots
  }

  /** Log, when some showtimes row has no slot row beside it, which keys lack one and which slot keys the film does
   *  have, so a write path that leaves showtimes without slots (or files the two under different keys) can be named
   *  from the log. A few a day at most. */
  private def reportUncovered(filmId: FilmId, showtimeKeys: Set[String], slotKeys: Set[String]): Unit = {
    val orphans = showtimeKeys -- slotKeys
    if orphans.nonEmpty then
      logger.info(s"MovieRepository.readVenues: film $filmId has showtimes without a slot row at " +
        s"${orphans.toSeq.sorted.map(_.replace('\u241f', '|')).mkString(", ")}; slot rows there: " +
        s"${slotKeys.toSeq.sorted.map(_.replace('\u241f', '|')).mkString(", ")}")
  }

  /** Union a row's stored `movie_slots` rows with whatever its `movies` document still
   *  embeds — see [[SlotsRepository.merge]] for why a union rather than "stored wins",
   *  and for the prod measurement that forced it.
   *
   *  An EMPTY `storedSlots` still means "fall back to the embedded map", but it no longer
   *  has to carry the weight of distinguishing a genuinely slot-less film from a failed
   *  read: [[SlotsRepository.findForFilmChecked]] answers that directly, and callers
   *  refuse to build a record at all when the read failed.
   *
   *  Re-derives the DISPLAY TITLE from the stitched record, because
   *  `StoredMovieDto.toDomain` could not: it named the film from the `movies`
   *  document's own `sourceData`, which the slot split leaves EMPTY, so
   *  `displayTitle` fell through to its fallback — the sanitized `_id` prefix —
   *  and every hydrated row came back as "Thecabinetofdrcaligari". The cache keyed
   *  the corpus under those mangled spellings (harmless for lookups, since
   *  `CacheKey` compares by `sanitize`), and the first `SettleReaper` pass after
   *  each boot then "re-spelled" every one of them back to the real title: 1240 of
   *  1603 UK rows rewritten under byte-identical `_id`s per deploy (prod,
   *  2026-07-28), plus the change-stream and read-model fan-out behind them. Only
   *  a single-word ASCII title ("Interstellar") round-tripped `sanitize` and stayed
   *  quiet — which is why ~22% of the corpus never churned. */
  def slotsInto(r: StoredMovieRecord, storedSlots: Map[String, SourceData])(using LatestTitleYear): StoredMovieRecord =
    if storedSlots.isEmpty then r
    else {
      val stitched = r.record.copy(data = SlotsRepository.merge(r.record.data, storedSlots))
      StoredMovieDto.fromStorage(r.id.value, Some(r.key(normalizer)), stitched, normalizer)
    }

  /** Decode one stored row and re-inject its slots from `movie_slots` and its showtimes
   *  from `screenings` — the per-film read-stitch shared by [[MongoMovieRepository.findById]] and the
   *  change-stream fan-out. Slots first: the showtime stitch keys off the slot map.
   *
   *  `None` when the SLOT or the SCREENINGS read failed. A migrated film's `movies`
   *  document holds no cinemas of its own, so a failed slot read would decode to a film
   *  with none at all, and a failed screenings read to one whose every cinema has no
   *  showtimes — and this is precisely the record the change-stream fan-out hands the
   *  read-model projector, whose `diffScreenings` then deletes every `web_screening` the
   *  film has. Declining to produce a record costs one missed re-projection, which the
   *  film's next write repeats; producing an empty one empties a live film off the site.
   *  `ShowtimeReading.Skipped` skips the `screenings` read entirely: the slots-only row. */
  def decode(dto: StoredMovieDto, showtimes: models.ShowtimeReading = models.ShowtimeReading.Included)(using LatestTitleYear): Option[StoredMovieRecord] = {
    val id          = FilmId(dto._id)
    val storedSlots = MovieSideStitch.read(slots)(_.findForFilmChecked(id))
    // Only read once the slots were: a failed slot read skips the row whatever the showtimes say.
    val read = MovieSideStitch.SideRead(storedSlots,
      storedSlots.flatMap(_ => MovieSideStitch.read(screenings.filter(_ => showtimes == models.ShowtimeReading.Included))(_.findForFilmChecked(id))))
    read.skipReason(id).foreach(logger.warn(_))
    read.both.map { case (slotRows, showtimeRows) => row(StoredMovieDto.toDomain(dto, normalizer), showtimeRows, slotRows) }
  }

  /** [[decode]] for many rows at once: the slots and the showtimes of all `dtos` read in ONE `filmId $in` each, not one
   *  pair per row. Each row's answer is [[decode]]'s: `None` when the slot or the screenings read failed (a failed batch
   *  read fails every row of it), keyed by the row's `_id`. */
  def decodeMany(dtos: Seq[StoredMovieDto])(using LatestTitleYear): Map[String, Option[StoredMovieRecord]] = {
    val ids         = dtos.map(dto => FilmId(dto._id)).toSet
    val storedSlots = slotRowsOf(ids)
    // Only read once the slots were, as in [[decode]].
    val showtimes   = storedSlots.flatMap(_ => screeningRowsOf(ids))
    dtos.map { dto =>
      val id   = FilmId(dto._id)
      val read = MovieSideStitch.SideRead(storedSlots.map(_.getOrElse(id, Map.empty)), showtimes.map(_.getOrElse(id, Map.empty)))
      read.skipReason(id).foreach(logger.warn(_))
      dto._id -> read.both.map { case (slotRows, showtimeRows) => row(StoredMovieDto.toDomain(dto, normalizer), showtimeRows, slotRows) }
    }.toMap
  }

  /** The slot rows of the films `ids`, by film — None when the read failed. */
  def slotRowsOf(ids: Set[FilmId]): Option[Map[FilmId, Map[String, SourceData]]] =
    MovieSideStitch.read(slots)(_.findForFilmsChecked(ids))

  /** The showtimes rows of the films `ids`, by film — None when the read failed. */
  def screeningRowsOf(ids: Set[FilmId]): Option[Map[FilmId, Map[String, Seq[Showtime]]]] =
    MovieSideStitch.read(screenings)(_.findForFilmsChecked(ids))

  /** Every film's slot rows — None when the read failed. */
  def allSlotRows(): Option[Map[FilmId, Map[String, SourceData]]] =
    MovieSideStitch.read(slots)(_.findAllChecked())
}

object MovieSideStitch {

  /** What the two side reads of one film's decode answered (`None`: that read failed, or was never made after the first
   *  one did): whether the row can be made whole, and if not why it is skipped. */
  final case class SideRead(slots: Option[Map[String, SourceData]], showtimes: Option[Map[String, Seq[Showtime]]]) {
    def both: Option[(Map[String, SourceData], Map[String, Seq[Showtime]])] = slots.zip(showtimes)

    def skipReason(filmId: FilmId): Option[String] =
      if slots.isEmpty then
        Some(s"MovieRepository: skipping $filmId — its movie_slots read failed, and serving the row " +
          "without them would present a live film as having no cinemas.")
      else if showtimes.isEmpty then
        Some(s"MovieRepository: skipping $filmId — its screenings read failed, and serving the row " +
          "without them would present a live film as having no showtimes.")
      else None
  }

  /** The film's slots at `cinemas` stitched from those venues' `slotRows` and `showtimeRows` ([[VenueSlots]]). None
   *  when a showtimes row has no slot row beside it (a whole-film read would take that slot from the `movies`
   *  document, which a venue read does not read) or a slot key names no per-title venue slot at `cinemas`. */
  def venueSlots(filmId: FilmId, cinemas: Set[models.Cinema], slotRows: Map[String, SourceData],
                 showtimeRows: Map[String, Seq[Showtime]]): Option[VenueSlots] = {
    val placed = slotRows.toSeq.map { (key, slot) =>
      Source.byWireKey(key).collect { case showing: models.CinemaShowing if cinemas(showing.cinema) => showing -> slot }
    }
    Option.when(showtimeRows.keySet.subsetOf(slotRows.keySet) && placed.forall(_.isDefined)) {
      val stitched = ScreeningsSplit.stitch(placed.flatten.toMap[Source, SourceData], showtimeRows)
      VenueSlots(filmId, cinemas.map(cinema => cinema -> stitched.toSeq.collect {
        case (showing: models.CinemaShowing, slot) if showing.cinema == cinema => showing -> slot }).toMap)
    }
  }
  /** A read of a side collection that may not be wired: an unwired one answers empty, a failed read None. */
  def read[R, K, A](repository: Option[R])(rows: R => tools.ReadOutcome[Map[K, A]]): Option[Map[K, A]] =
    repository.fold(Option(Map.empty[K, A]))(rows(_).answered)
}
