package services.movies

import models.{CacheKey, FilmId, MovieRecord}

/** Seeds a cache with a film as the identity projection writes it ([[CaffeineMovieCache.writeProjected]], the cache's real write
 *  path): under the id the key already has, else a fresh one, the record stored whole. For specs of what READS or later
 *  updates a row; the outcome is the write's, for a spec of a store that refuses it. */
object ProjectedRows {
  def write(cache: CaffeineMovieCache, key: CacheKey, record: MovieRecord): WriteOutcome =
    cache.writeProjected(cache.idOf(key).getOrElse(FilmId.fresh(key, cache.indexSnapshot.valuesIterator.toSet)), key, record, _root_.tools.SpecClock.PinnedInstant)
}
