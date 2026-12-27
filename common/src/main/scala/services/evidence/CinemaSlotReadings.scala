package services.evidence

import tools.Spaces.trimmed
import models.{Cinema, MovieRecord, RecordFacts, SourceData}
import services.titles.{RepresentativeSlots, TitleNormalizer}

/**
 * A record's readings built on its ONE representative slot per venue ([[cinemaData]]): the evidence a resolution
 * searches from, the display title, genres, age rating and original titles. They live here, not on
 * [[models.MovieRecord]], because picking that slot is title logic ([[RepresentativeSlots]]: a decorated listing gives
 * way to the bare one) and models sit below it. The readings are the surface; what each source contributes by priority
 * is [[RecordFacts]]'.
 *
 * Extension methods, members of [[LatestTitleYear]] (which mixes this in): every reading needs that year to tell a
 * sequel's number from a year, so wherever one is given -- `record.cinemaData` already asked for it -- the readings are
 * in scope with no import. Where the year is a plain value (a Twirl template's parameter), import
 * `services.evidence.CinemaSlotReadings.*`.
 */
trait CinemaSlotReadings {

  extension (record: MovieRecord) {

    /** One representative slot per cinema — the keyed view detail enrichment, the
     *  published [[evidence]] and the [[displayTitle]] vote read. A venue listing the film
     *  several ways (plain, a senior-club screening, a cheap-Tuesday promo) is represented
     *  by its LEAST-decorated listing — see [[RepresentativeSlots]]; it used to be whichever
     *  title sorted last, which named rows after promotions. Consumers that need EVERY
     *  slot (the display split, divert) use [[cinemaShowings]]; consumers that only ask
     *  WHICH venues are present use [[slotCinemas]]. `latestYear` is what tells a sequel's
     *  number from a year in that decoration test ("Odyssey 2027"), so every accessor built on
     *  this view takes it from its caller's clock. */
    def cinemaData(using latestYear: LatestTitleYear): Map[Cinema, SourceData] = RepresentativeSlots.of(record, latestYear.value)

    /** What the cinemas published about this film — the only evidence a TMDB
     *  resolution is searched from or judged against. Cinema slots only; see
     *  [[FilmEvidence]] for why the derived slots are excluded. */
    def evidence(using LatestTitleYear): FilmEvidence = FilmEvidence.of(record)

    /** Cinema-only iteration in the same priority order — used by accessors
     *  that should *not* fall back to TMDB/IMDb (e.g. `cinemaOriginalTitle`,
     *  which is specifically the cinema-reported English title used as a
     *  TMDB-search hint). */
    private def prioritizedCinema(using LatestTitleYear): Seq[(Cinema, SourceData)] = RecordFacts.prioritized(cinemaData)

    /** Display title for the row, derived deterministically (no scrape-order
     *  dependence) by the shared `chooseDisplay` ladder: dominant clean form
     *  across the per-cinema reported titles → the `Tmdb` slot's Polish title
     *  (when it shares that identity and is well-formed) → the cinema
     *  `preferredDisplay` ladder → `recase`. A trailing bracketed year equal to
     *  [[resolvedYear]] — the year the card prints beside the title — is dropped from
     *  every spelling first.
     *
     *  Caller supplies cleanTitle (the post-decoration-strip anchor the cache keys
     *  the row by) because the record itself doesn't carry it; it's the fallback
     *  when no cinema is scraping yet (TMDB-only row).
     *
     *  `extraCinemaTitles` are cinema-reported titles this record does not itself carry —
     *  the slots a MIGRATED film keeps in `movie_slots` while its `movies` document reports
     *  none. They join the VOTE and nothing else, so a caller can make the ladder see the
     *  whole film without putting foreign slots into a record something is about to persist.
     *
     *  `normalizer` is an ordinary parameter, not a context one: the display
     *  ladder is country-specific, and the Twirl templates that render a row have
     *  no given in scope — making it implicit silently broke `web`. */
    def displayTitle(cleanTitle: String, normalizer: TitleNormalizer,
                     extraCinemaTitles: Seq[String] = Nil)(using LatestTitleYear): String =
      normalizer.chooseDisplay(
        perCinemaTitles = cinemaData.values.flatMap(_.title).toSeq ++ extraCinemaTitles,
        fallback        = cleanTitle,
        tmdbTitle       = RecordFacts.tmdbTitle(record),
        shownYear       = record.resolvedYear)

    /** Genre names, TMDB-first ([[RecordFacts.genres]]). */
    def genres(using LatestTitleYear): Seq[String] = RecordFacts.genres(record, prioritizedCinema)

    /** Age rating / certificate, cinema-first ([[RecordFacts.ageRating]]). */
    def ageRating(using LatestTitleYear): Option[String] = RecordFacts.ageRating(record, prioritizedCinema)

    /** Best available original (production-language) title across sources ([[RecordFacts.anyOriginalTitle]]). */
    def anyOriginalTitle(using LatestTitleYear): Option[String] = RecordFacts.anyOriginalTitle(record, evidence.originalTitle)

    /** The original title worth showing alongside `displayed` — present, and
     *  not merely a case/whitespace re-spelling of the title already on screen.
     *  An English-language film carries the same string as both its cinema
     *  title and its original title, so showing it would just repeat the line.
     *  Centralising the "is it redundant?" test here lets every frontend render
     *  the result unconditionally. */
    def distinctOriginalTitle(displayed: String)(using LatestTitleYear): Option[String] =
      anyOriginalTitle.map(_.trimmed).filter(_.nonEmpty)
        .filterNot(_.equalsIgnoreCase(displayed.trimmed))
  }
}

object CinemaSlotReadings extends CinemaSlotReadings
