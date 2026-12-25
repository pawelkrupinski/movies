package services.enrichment

import models.{CacheKey, TmdbId}

import clients.TmdbClient
import services.movies.MovieCache
import services.resolution.ResolutionCache

/** Each URL-keyed rating site's port run by the shared flow, as the composition root (`RatingsWiring`) builds them,
 *  for the specs: the site's collaborators in, its `SiteRatings` out. */
object SiteRatingsOf {
  type Cadence = (CacheKey, Option[TmdbId], Option[String]) => Unit
  private val silent: Cadence = (_, _, _) => ()

  /** A TMDB the spec never reaches: its HTTP fails on any request, so a flow that asks it fails loudly. */
  def noTmdb: TmdbClient = new clients.HttpTmdbClient(clients.tools.FailingHttpFetch.Unexpected, apiKey = None, bodies = new _root_.tools.JsonBodies)

  /** The film every site searches by, over the cache's title rules, as the wiring builds it. */
  def films(cache: MovieCache, tmdb: TmdbClient): RatingSiteFilms = new RatingSiteFilms(tmdb, cache.normalizer)

  def metacritic(cache: MovieCache, tmdb: TmdbClient, metacritic: MetacriticClient,
                 mcLinkCache: ResolutionCache = ResolutionCache.passthrough, cadenceRecorder: Cadence = silent,
                 clock: java.time.Clock = tools.SpecClock.Pinned): SiteRatings[Int] =
    new SiteRatings(cache, new MetascoreRatings(films(cache, tmdb), metacritic, cache.normalizer, clock, mcLinkCache), RatingColumns.Metacritic,
      tools.SpecStopwatch.Frozen, clock, cadenceRecorder)

  def rottenTomatoes(cache: MovieCache, tmdb: TmdbClient, rt: RottenTomatoesClient,
                     rtLinkCache: ResolutionCache = ResolutionCache.passthrough, cadenceRecorder: Cadence = silent): SiteRatings[Int] =
    new SiteRatings(cache, new RottenTomatoesRatings(films(cache, tmdb), rt, cache.normalizer, rtLinkCache), RatingColumns.RottenTomatoes,
      tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned, cadenceRecorder)

  def filmweb(cache: MovieCache, tmdb: TmdbClient, filmweb: FilmwebClient,
              filmwebLinkCache: ResolutionCache = ResolutionCache.passthrough,
              onImdbIdMissing: (String, Option[Int], String) => Unit = (_, _, _) => (),
              cadenceRecorder: Cadence = silent): SiteRatings[Double] =
    new SiteRatings(cache, new FilmwebRatings(films(cache, tmdb), filmweb, cache.normalizer, filmwebLinkCache, onImdbIdMissing),
      RatingColumns.Filmweb, tools.SpecStopwatch.Frozen, tools.SpecClock.Pinned, cadenceRecorder)
}
