package integration

import models.{FilmId, MovieRecord, Multikino, Showtime, Source, SourceData, TmdbId}
import services.movies.MongoMovieRepository
import tools.SpecClock.given

/** "Anora" (2024) at Multikino, on its page there, with one showing. */
object StoredAnora {
  val when: java.time.LocalDateTime = java.time.LocalDateTime.parse("2031-06-12T18:00")

  /** The film written to `repository`: its id there. */
  def in(repository: MongoMovieRepository): FilmId = {
    repository.upsert("Anora", Some(2024), MovieRecord(tmdbId = Some(TmdbId(1064213)), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Anora"), filmUrl = Some("https://mk/anora"), showtimes = Seq(Showtime(when, None))))))
    repository.findAll().head.id
  }
}
