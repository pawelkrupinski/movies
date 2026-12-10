package tools

import java.time.LocalDateTime

import models.{MovieRecord, Multikino, Showtime, Source, SourceData, TmdbId}

/** A film of 2024 rated 7, showing once at Multikino alone. */
object MultikinoFilm {
  def record(title: String, tmdbId: Int, poster: String): MovieRecord =
    MovieRecord(imdbRating = Some(7.0), tmdbId = Some(TmdbId(tmdbId)), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some(title), releaseYear = Some(2024), filmUrl = Some(s"https://mk/$tmdbId"), posterUrl = Some(poster),
        showtimes = Seq(Showtime(LocalDateTime.parse("2026-06-12T20:00"), bookingUrl = Some("https://book"))))))
}
