package modules.moviestore

import java.time.Clock

import org.mongodb.scala.MongoDatabase
import services.movies.{ScreeningsRepository, SlotsRepository}
import services.titles.TitleNormalizer
import tools.Stopwatch

/**
 * What a movies store is built over:
 *
 *  - `sharedDb`: the database, handed in by the composition root (a `MongoConnection`'s, whose client the store
 *    borrows and never closes). `None` (no Mongo configured, or the connection failed) leaves the store disabled.
 *  - `clock`: every `updatedAt` is a stamp from one strictly increasing sequence over it, never a bare reading.
 *  - `stopwatch`: the corpus scan's timings (and the change stream's resume-token throttle and decoder log).
 *  - `normalizer`: the country whose rules derive a row's `_id`. REQUIRED, not defaulted: a silent fallback on a
 *    production persistence path is the 2026 incident.
 *  - `screenings`: showtimes live in the separate `screenings` collection, not embedded in the `movies` document.
 *    Wiring it turns the split ON: `movies` is written WITHOUT showtimes, reads stitch them back, and a `screenings`
 *    change is fanned out as a stitched record. `None` keeps the plain embedded shape (maintenance scripts/tests).
 *  - `slots`: the per-cinema SourceData slots, split out of `movies.sourceData` into `movie_slots` (see
 *    [[services.movies.SlotsRepository]]). Wiring it turns on DUAL WRITE only; `None` writes nothing extra.
 */
final case class MovieStoreSources(
  sharedDb:   Option[MongoDatabase],
  clock:      Clock,
  stopwatch:  Stopwatch,
  normalizer: TitleNormalizer,
  screenings: Option[ScreeningsRepository] = None,
  slots:      Option[SlotsRepository]      = None
)
