package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.{Dependency, Question}

/** What a correction reading notes as it goes, the pair its parts hand on together: `reads`, the dependencies it read
 *  with the digest each was read at (the receipt in the making), and `asked`, the questions it put to the apply, each read
 *  again when its answer is filed. Filled by [[CorrectionReading.correctionOf]] and its parts, then filed in the take's
 *  receipt. */
private[agreement] final class ReadingNotes {
  val reads: mutable.Map[Dependency, Long] = mutable.Map.empty
  val asked: mutable.Set[Question]         = mutable.Set.empty
}
