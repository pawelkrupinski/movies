package services.enrichment

import models.{CacheKey, ImdbId}
import models.MovieRecord
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

import java.time.Instant

/** How the OMDb id backfill asks OMDb for a row's film: original (production, English) title first — OMDb is an
 *  English DB — then the cinema display title, with the row's year and directors to corroborate a hit. */
final class OmdbSearch(omdb: OMDbClient, normalizer: TitleNormalizer) {

  /** The film's IMDb id as OMDb gives it, or None. A sweep's `ask` is [[OmdbAsk.Bulk]]: leftover budget only, paced; a
   *  single film's is one somebody is waiting on; `at` the ask's one instant. A read that FAILED throws ([[OMDbClient.findImdbId]]). */
  def imdbIdOf(key: CacheKey, row: MovieRecord, ask: OmdbAsk, at: Instant)(using LatestTitleYear): Option[ImdbId] =
    omdb.findImdbId((row.originalTitle.toSeq :+ label(key, row)).distinct, key.year, row.director.toSet, at, ask)

  /** The film's display title. */
  def label(key: CacheKey, row: MovieRecord)(using LatestTitleYear): String = row.displayTitle(key.cleanTitle, normalizer)
}
