package services.movies

import java.time.LocalDateTime

import models.{MovieRecord, Multikino, Showtime, Source, SourceData}

/** "Sirat" as Multikino alone lists it, twice an evening. */
trait SiratAtMultikino {
  protected val showtimes: Seq[Showtime] = Seq(
    Showtime(LocalDateTime.of(2026, 8, 1, 18, 0), None),
    Showtime(LocalDateTime.of(2026, 8, 1, 20, 30), None))

  protected def record(sd: SourceData): MovieRecord = MovieRecord(data = Map[Source, SourceData](Multikino -> sd))
}
