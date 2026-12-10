package integration

import models.{KinoMuranow, MovieRecord, Multikino, Showtime, Source, SourceData}

import java.time.LocalDateTime

/** A film at two venues, so a rewrite of its rows is a MULTI-row one: a single-slot film would rewrite one document and prove
 *  nothing about the shape that hurts. */
object TwoVenueFilm {
  /** `title` at Multikino at `at` and at Kino Muranów two hours later. */
  def showing(title: String, at: LocalDateTime): MovieRecord =
    MovieRecord(data = Map[Source, SourceData](
      Multikino   -> SourceData(title = Some(title), showtimes = Seq(Showtime(at, None))),
      KinoMuranow -> SourceData(title = Some(title), showtimes = Seq(Showtime(at.plusHours(2), None)))))
}
