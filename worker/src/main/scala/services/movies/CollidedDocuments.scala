package services.movies

import models.{MovieRecord, MovieRecordMerge, StoredMovieRecord}

/** The documents a rehydrate found under one key ([[CorpusHydrate]]), read again and merged into the film they are. */
private[movies] object CollidedDocuments {
  /** The union of one collided key's documents `reads` again, or None when one of them could not be read (a union of what
   *  could be read would drop the rest's showtimes); Some(None) when none is left, a document deleted since the scan
   *  being no longer part of the film. */
  def unionOf(reads: Seq[tools.ReadOutcome[StoredMovieRecord]]): Option[Option[MovieRecord]] =
    Option.when(reads.forall {
      case _: tools.ReadOutcome.Absent => true
      case read                        => read.answered.isDefined
    }) {
      reads.flatMap(_.answered).map(_.record) match {
        case first +: rest => Some(MovieRecordMerge.unionAll(first, rest*))
        case _             => None
      }
    }
}
