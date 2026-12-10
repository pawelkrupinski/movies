package services.movies

import models.{ImdbId, MovieRecord, SourceData, TmdbId}

/** A film with every fact a round trip through a store could lose, none of them the field's default. */
object EnrichedFilm {

  /** Its record: the ids, ratings and links enrichment fills. */
  val record: MovieRecord = MovieRecord(
    imdbId            = Some(ImdbId("tt0000001")),
    imdbRating        = Some(7.5),
    metascore         = Some(80),
    filmwebUrl        = Some("https://www.filmweb.pl/film/Test-1900-1"),
    filmwebRating     = Some(7.2),
    rottenTomatoes    = Some(91),
    tmdbId            = Some(TmdbId(424242)),
    tmdbBasis         = Some(services.resolution.TmdbBasis.DirectorWalk.toString),
    metacriticUrl     = Some("https://www.metacritic.com/movie/test"),
    rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/test"))

  /** Its slot at one cinema, as the cinema describes it; `title` as the page prints it. */
  def slot(title: String): SourceData = SourceData(
    title          = Some(title),
    synopsis       = Some("cinema synopsis"),
    cast           = Seq("cast list"),
    director       = Seq("dir"),
    runtimeMinutes = Some(123),
    releaseYear    = Some(2025),
    countries      = Seq("Polska", "Francja"),
    posterUrl      = Some("https://example/poster.jpg"),
    filmUrl        = Some("https://example/film"))
}
