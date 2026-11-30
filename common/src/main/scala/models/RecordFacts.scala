package models

/** What a record's sources say of a fact, by each fact's source priority: its genres TMDB-first, its age rating
 *  cinema-first, its original title TMDB's, IMDb's, the cinemas', then Filmweb's. Over the record's representative
 *  cinema slots, as `services.evidence.CinemaSlotReadings` hands them in (`cinemaFirst`, in [[prioritized]] order). */
object RecordFacts {

  /** The title TMDB's slot carries: the display ladder's second rung. */
  def tmdbTitle(record: MovieRecord): Option[String] = record.data.get(Tmdb).flatMap(_.title)

  /** Cinema slots in source priority order, then by venue name. */
  def prioritized(cinemaData: Map[Cinema, SourceData]): Seq[(Cinema, SourceData)] =
    cinemaData.toSeq.sortBy { case (c, _) => (Source.priority.getOrElse(c, Int.MaxValue), c.displayName) }

  /** Genre names — first non-empty list in genre-priority
   *  order: TMDB → Filmweb → cinema slots (in their normal priority order).
   *  Unlike `countries`, we don't union across sources because each source
   *  has its own taxonomy and spelling (TMDB's "Sci-Fi" vs Helios'
   *  "science fiction"); unioning would surface inconsistent labels for the
   *  same concept. Each list is spelled as the genre master set names it in the screening country's
   *  language ([[SlotFields.genres]]): a slot keeps the spelling it was stored with
   *  until its source is read again (a TMDB slot fetched before the set printed "film TV"), and a
   *  placeholder ("Unknown") is no genre, so the next source's list is taken instead. */
  def genres(record: MovieRecord, cinemaFirst: Seq[(Cinema, SourceData)]): Seq[String] = {
    val language = record.screeningLanguage
    def served(genres: Seq[String]): Seq[String] = language.fold(genres)(SlotFields.genres(genres, _))
    def slotGenres(s: Source): Seq[String] = record.data.get(s).map(slot => served(slot.genres)).getOrElse(Seq.empty)
    val tmdb    = slotGenres(Tmdb)
    val filmweb = slotGenres(Filmweb)
    if (tmdb.nonEmpty)    tmdb
    else if (filmweb.nonEmpty) filmweb
    else cinemaFirst.iterator.map(slot => served(slot._2.genres)).find(_.nonEmpty).getOrElse(Seq.empty)
  }

  /** Age rating / certificate, CINEMA-first: the local screening venue's
   *  certificate (BBFC in the UK) is the authoritative one for that country,
   *  unlike TMDB's multi-country certification. Falls back to a `Tmdb` slot's
   *  value only if no cinema carries one. Verbatim per source — no cross-scheme
   *  normalisation (a UK "15" and a German "FSK 16" are different labels for
   *  different audiences). */
  def ageRating(record: MovieRecord, cinemaFirst: Seq[(Cinema, SourceData)]): Option[String] =
    cinemaFirst.iterator.flatMap(_._2.ageRating).find(_.nonEmpty)
      .orElse(record.data.get(Tmdb).flatMap(_.ageRating))

  /** Best available original (production-language) title across sources —
   *  the TMDB-resolved one first, then IMDb's `originalTitleText`, then
   *  whatever a cinema's own API exposed (`cinemas`: only Multikino does), then Filmweb's
   *  `/info` originalTitle as a last-resort gap-filler (surfaces on a
   *  Filmweb-only row TMDB never resolved). None when no source supplied one.
   *  Distinct from `originalTitle`, which is TMDB-only and stays that way for
   *  the search/URL fallbacks that rely on it. */
  def anyOriginalTitle(record: MovieRecord, cinemas: => Option[String]): Option[String] =
    record.originalTitle
      .orElse(record.data.get(Imdb).flatMap(_.originalTitle))
      .orElse(cinemas)
      .orElse(record.data.get(Filmweb).flatMap(_.originalTitle))
}
