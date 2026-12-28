package services.corpus

import tools.Spaces.trimmed
import scala.util.{Failure, Try}

import clients.TmdbClient
import models.{MovieRecord, SlotFields, Source, SourceData, TitleSearch, Tmdb, TmdbId}
import services.identity.StoredIdentityConfidence
import services.identity.measures.PinnedGateMeasures
import services.identity.vocabulary.Hit
import services.tasks.TaskWorker

/** The record a TMDB film's details make ([[MovieService]]): what TMDB answered for the film ([[Fetched]]) built, purely,
 *  into the row's record, its cinema data and its ratings carried forward. */
object TmdbResolution {

  /** What TMDB answered for film `tmdbId`, all read before a record is built from it: its cross-reference ids, its full
   *  details, its English release title, and the row's title searches as measured (the carried ones too). */
  final case class Fetched(tmdbId: TmdbId, externalIds: TmdbClient.ExternalIds, details: TmdbClient.FullDetails,
                           englishTitle: Option[String], titleSearches: Seq[TitleSearch])

  /** The cross-reference ids TMDB `read`: the row's own when TMDB answers that it has none, and none at all when it did not
   *  answer (not [[TaskWorker.failedDefinitively]]), so nothing is applied and the next projection asks again. */
  private[corpus] def answeredIds(read: Try[TmdbClient.ExternalIds], row: MovieRecord): Option[TmdbClient.ExternalIds] =
    read match {
      case Failure(e) if !TaskWorker.failedDefinitively(e) => None
      case _ => Some(read.getOrElse(TmdbClient.ExternalIds(row.imdbId, row.wikidataId)))
    }

  /** The title searches `row`'s slot measured that stay while the film does: none for another film, which is measured afresh. */
  private[corpus] def carriedSearches(row: MovieRecord, tmdbId: TmdbId): Seq[TitleSearch] =
    if differentFilm(row, tmdbId) then Nil else row.data.getOrElse(Tmdb, SourceData()).titleSearches

  /** Whether `row` is another TMDB film than `tmdbId`: a row resolving for the first time is none. */
  private[corpus] def differentFilm(row: MovieRecord, tmdbId: TmdbId): Boolean = row.tmdbId.exists(_ != tmdbId)

  /** Build the resolved `MovieRecord` from a film's TMDB details + the row's `existing`
   *  record — pure (no cache, no lock): how a resolution writes the TMDB-side fields
   *  + `Tmdb` slot while carrying the cinema-side data and score fields forward.
   *
   *  The previously-known `imdbId`/`wikidataId` are preserved when TMDB resolved the
   *  same film (same `tmdbId`) but momentarily dropped a cross-reference —
   *  happens for very recent releases and occasional TMDB data hiccups. A
   *  DIFFERENT tmdbId accepts the new film's ids (even None) so a stale id
   *  can't leak across.
   *
   *  Every rating url and score describes a FILM, so they follow the film.
   *  Carrying them forward unconditionally meant a corrected row kept the WRONG
   *  film's numbers until each source's own refresh cadence came round: prod
   *  served Michel Franco's "Dreams" with the Norwegian film's
   *  `/movie/dreams-drommer` and metascore 81 long after the tmdbId was fixed.
   *  The trigger is a film that demonstrably CHANGED — not merely "not the same
   *  one". A row resolving for the FIRST time has no previous tmdbId, so there is
   *  nothing stale to drop and a rating a refresher already wrote must survive
   *  (the since-deleted `TmdbCarryForwardReadFailureSpec`). Once cleared, the `*Ratings` enrichers
   *  re-resolve from the new identity.
   *
   *  The row keeps the TMDB basis it already recorded: a fill by id asserts none of its own. */
  def resolved(fetched: Fetched, existing: MovieRecord, language: java.util.Locale): MovieRecord = {
    val Fetched(tmdbId, externalIds, details, _, _) = fetched
    val sameFilm      = existing.tmdbId.contains(tmdbId)
    val differentFilm = TmdbResolution.differentFilm(existing, tmdbId)
    def ifSameFilm[A](value: Option[A]): Option[A] = if differentFilm then None else value
    MovieRecord(
      imdbId            = externalIds.imdbId.orElse(if sameFilm then existing.imdbId else None),
      imdbRating        = ifSameFilm(existing.imdbRating),
      metascore         = ifSameFilm(existing.metascore),
      filmwebUrl        = ifSameFilm(existing.filmwebUrl),
      filmwebRating     = ifSameFilm(existing.filmwebRating),
      rottenTomatoes    = ifSameFilm(existing.rottenTomatoes),
      tmdbId            = Some(tmdbId),
      // Keep the EVIDENCE beside the conclusion. Without it a guess from a bare
      // title is indistinguishable ever after from an answer a director's
      // filmography confirmed — which is how five wrong resolutions survived weeks
      // in prod on rows that had since acquired the hints to correct them.
      tmdbBasis         = existing.tmdbBasis,
      // whether the identity take it resolved is provisional is the projection's, which hands it the record to complete
      tmdbTake          = existing.tmdbTake,
      wikidataId        = externalIds.wikidataId.orElse(if sameFilm then existing.wikidataId else None),
      metacriticUrl     = ifSameFilm(existing.metacriticUrl),
      rottenTomatoesUrl = ifSameFilm(existing.rottenTomatoesUrl),
      // Carry the cinema-side fields forward — the TMDB stage doesn't own cinema
      // data; without this a fresh resolve would wipe every cinema's slot.
      data              = existing.data + ((Tmdb: Source) -> resolvedTmdbSlot(fetched, existing, language))
    )
  }

  /** The row's `Tmdb` slot after a resolution to `fetched`'s film, from its full TMDB record (fetched in a single round-trip),
   *  so the slot carries the localized synopsis, director, cast, runtime, year, countries and poster. */
  private def resolvedTmdbSlot(fetched: Fetched, existing: MovieRecord, language: java.util.Locale): SourceData = {
    val existingTmdbSlot = existing.data.getOrElse(Tmdb, SourceData())
    // TMDB's English release title (en-US `title`, via the same `details` call MC/RT use). For a non-Latin-original
    // film whose Polish `title` and `originalTitle` both differ from the English title a cinema lists it under
    // ("Left-Handed Girl"), this is the title a cinema's English listing names it by (see `SourceData.englishTitle`).
    detailsSlot(fetched.details, existingTmdbSlot, language).copy(
      englishTitle  = fetched.englishTitle.orElse(existingTmdbSlot.englishTitle),
      // Where the film stands in each of the row's listing titles' own yearless TMDB searches -- the identity evidence the
      // rating gate scores (`StoredIdentityConfidence`): `fetched` kept them while the film stays the same, a different film measured afresh.
      titleSearches = fetched.titleSearches)
  }

  /** The `Tmdb` slot from fetched details `d`, each field falling back to what the slot already held. */
  private def detailsSlot(d: TmdbClient.FullDetails, existingTmdbSlot: SourceData, language: java.util.Locale): SourceData = {
    // Whether the slot we're merging onto was fetched in the language we're
    // fetching in NOW. When it wasn't — the stale-language re-resolve
    // the since-deleted `UnresolvedTmdbReaper` existed to drive — its LOCALIZED text (title,
    // synopsis, countries, genres, poster) is exactly the wrong-language content we came
    // to replace, so it is not `carried` as a fallback. Letting it
    // through while stamping the slot with the new language would seal the row
    // in: it reads as correctly-localised, and the reaper never looks again.
    // Language-neutral fields (runtime, year, cast, director) carry over as before.
    val carried =
      if existingTmdbSlot.fetchedLanguageTag == language.toLanguageTag then existingTmdbSlot
      else existingTmdbSlot.copy(title = None, synopsis = None, countries = Nil, genres = Nil, posterUrl = None)
    SourceData(
      title          = d.title.orElse(carried.title),
      originalTitle  = d.originalTitle.orElse(carried.originalTitle),
      synopsis       = d.synopsis.orElse(carried.synopsis),
      cast           = nonEmptyOr(d.cast, carried.cast),
      director       = nonEmptyOr(d.director, carried.director),
      runtimeMinutes = d.runtimeMinutes.orElse(carried.runtimeMinutes),
      releaseYear    = d.releaseYear.orElse(carried.releaseYear),
      // Canonicalise TMDB's country names in the SAME language TMDB returned
      // them (the client's deployment language): Poland folds "United States
      // of America" → "USA" to match the strings cinemas write; a non-Polish
      // deployment keeps TMDB's already-localised name ("United Kingdom") so
      // it isn't mislabelled with a Polish one.
      countries      = if d.countries.nonEmpty then SlotFields.countries(d.countries, language) else carried.countries,
      genres         = nonEmptyOr(d.genres, carried.genres),
      posterUrl      = d.posterUrl.orElse(carried.posterUrl),
      // Per-country age rating (TMDB's certification for the deployment country) —
      // the fallback beneath any cinema-scraped rating (MovieRecord.ageRating is
      // cinema-first). Carried forward if a re-resolve returns none.
      ageRating      = d.ageRating.orElse(carried.ageRating),
      // Stamp the language these fields were fetched in, so a slot frozen by a
      // pre-locale-fix resolve is detectable rather than silently Polish forever.
      language       = Some(language.toLanguageTag)
    )
  }

  private def nonEmptyOr[A](fetched: Seq[A], carried: Seq[A]): Seq[A] = if fetched.nonEmpty then fetched else carried

  /** `PinnedGateMeasures.titleSearch` (the live gate's frozen measurement: a resolver change in
   *  shadow never moves a stored row) for every distinct listing title of `row` the same film's slot
   *  has not measured yet (`carried`), over `search` (live yearless searches in TMDB's own order). Measured once per film
   *  and title: a re-resolve to the same film — most of them answered off the id cache — asks TMDB nothing more. */
  def measuredSearches(tmdbId: TmdbId, row: MovieRecord, carried: Seq[TitleSearch], search: String => Option[Seq[Hit]]): Seq[TitleSearch] = {
    val known    = carried.map(_.titleKey).toSet
    val listings = titleSearchListings(row.cinemaShowings.map(_._2))
      .filterNot(l => known(PinnedGateMeasures.key(l.title)))
    (carried ++ listings.flatMap(PinnedGateMeasures.titleSearch(_, tmdbId, search))).sortBy(_.titleKey)
  }

  /** The listings a film's title searches are measured for ([[measuredSearches]]): one per title
   *  key, the first in a TOTAL order on everything a listing holds -- a pure function of the slots, whatever order
   *  they come in. Two venues billing "Der Fremde" under different original titles ("The Stranger", "L'Etranger")
   *  search differently, and the tie, left to the slots' map order, measured whichever one the JVM's identity-hash
   *  order put first: Germany's order passes in two JVMs disagreed on 6 films' TMDB title searches. */
  private[corpus] def titleSearchListings(slots: Seq[SourceData]): Seq[services.identity.measures.MeasuredListing] =
    slots.map(StoredIdentityConfidence.listing).filter(_.title.trimmed.nonEmpty)
      .sortBy(l => (l.title, l.rawTitle.getOrElse(""), l.originalTitle.getOrElse(""), l.year.getOrElse(0), l.runtime.getOrElse(0),
                    l.directors.mkString("\u0000"), l.countries.mkString("\u0000")))
      .distinctBy(l => PinnedGateMeasures.key(l.title))
}
