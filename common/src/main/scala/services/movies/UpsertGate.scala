package services.movies

import scala.util.Try

/** What the duplicate-key pre-check's read says about a whole-record upsert ([[WholeRecordUpsert]]). */
enum UpsertGate {
  /** The check could not be read: not knowing is no answer, so the upsert fails whole. */
  case Unknown(cause: Throwable)
  /** Another document holds the identity: the upsert is refused whole. */
  case Held
  case Clear
}

object UpsertGate {
  def of(collision: Try[Boolean]): UpsertGate =
    collision.fold(Unknown.apply, held => if (held) Held else Clear)
}

/** What the `movies` replace of a whole-record upsert came to. */
enum UpsertLanding {
  case Landed
  /** A sibling landed the same key/tmdbId between the pre-check's read and this write (`detail` the driver's message). */
  case Held(detail: String)
}

object UpsertLanding {
  /** The replace `attempt` as a landing: a duplicate-key refusal (`duplicateKey`) is the residual race the pre-check
   *  cannot see, any other failure is the attempt's own. */
  def of(attempt: Try[Unit], duplicateKey: Throwable => Boolean): Try[UpsertLanding] =
    attempt.map(_ => Landed: UpsertLanding).recover { case exception if duplicateKey(exception) => Held(exception.getMessage) }
}
