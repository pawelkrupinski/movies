package modules.moviestore

import scala.concurrent.duration.*

import org.mongodb.scala.MongoCollection
import services.movies.{DecodeFailureMetrics, InPlaceMovieUpdate, RepositoryWriteMetrics, StoredMovieDto}

/**
 * The knobs of a movies store beyond what it is built over ([[MovieStoreSources]]); every one defaults to production's.
 *
 *  - `findAllBatchSize`: the cursor page size of the keyset-paged corpus scan — the cap on how many rows any ONE
 *    cursor delivers before the next `_id`-keyset page. Bounds the async driver's synchronous read-completion depth
 *    so a full-corpus read can't StackOverflow, and for `foreachRecord` caps heap. Injectable so tests can force
 *    multiple pages with a handful of rows.
 *  - `foreachRecordBatchAttempts` / `foreachRecordBatchBackoff`: the per-batch retry budget of the scan; a batch
 *    that fails transiently is retried with backoff before the whole scan is declared incomplete.
 *  - `writeMetrics`: where a write that THREW is counted — see [[services.movies.WriteOutcome]].
 *  - `decodeFailures`: where a `movies` document the codec could not decode is counted.
 *  - `dottedReplaceRead`: wraps the read of the stored document the dotted-name fallback of [[InPlaceMovieUpdate]]
 *    patches — a seam a spec uses to land another write between that read and the replace; production passes none.
 *  - `onClose`: run when the store closes — for an owner of the connection that is not the composition root (a script).
 */
final case class MovieStoreTuning(
  findAllBatchSize:           Int                                    = 200,
  foreachRecordBatchAttempts: Int                                    = 4,
  foreachRecordBatchBackoff:  FiniteDuration                         = DefaultRecordBatchBackoff,
  writeMetrics:               RepositoryWriteMetrics                 = RepositoryWriteMetrics.noop,
  decodeFailures:             DecodeFailureMetrics                   = DecodeFailureMetrics.noop,
  dottedReplaceRead:          MovieStoreTuning.DottedReplaceRead => MovieStoreTuning.DottedReplaceRead = identity,
  onClose:                    () => Unit                             = () => ()
)

object MovieStoreTuning {
  private val DefaultRecordBatchBackoff = 500.millis
  /** The read of the stored document the dotted-name fallback patches, from a collection and an `_id`. */
  type DottedReplaceRead = (MongoCollection[StoredMovieDto], String) => Option[InPlaceMovieUpdate.ReadDocument]
}
