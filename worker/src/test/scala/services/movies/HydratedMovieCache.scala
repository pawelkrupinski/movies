package services.movies

import services.movies.SingleCountryNormalizer.titleNormalizer

object HydratedMovieCache {

  /** The movie cache over `repository` as the specs read it: boot-hydrated, on the pinned spec clock and the default country's normalizer. */
  def over(repository: MovieRepository & MovieChangeFeed): CaffeineMovieCache =
    new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
}
