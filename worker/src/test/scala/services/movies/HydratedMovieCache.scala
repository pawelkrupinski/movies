package services.movies

import models.MovieRecord
import services.movies.SingleCountryNormalizer.titleNormalizer

object HydratedMovieCache {

  /** The movie cache over a store of its own holding `films`, each by its title and year. */
  def holding(films: (String, Option[Int], MovieRecord)*): CaffeineMovieCache =
    over(new InMemoryMovieRepository(films, normalizer = titleNormalizer))

  /** The movie cache over `repository` as the specs read it: boot-hydrated, on the pinned spec clock and the default country's normalizer. */
  def over(repository: MovieRepository & MovieChangeFeed): CaffeineMovieCache =
    new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned, stringPool = new _root_.models.StringPool).bootHydrated()
}
