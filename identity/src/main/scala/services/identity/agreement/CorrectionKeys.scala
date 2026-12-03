package services.identity.agreement

import services.identity.vocabulary.Question

/** One question of a model take's CORRECTION as it is decided in rounds ([[HeldAnswers]], [[CorrectionRounds.decided]])
 *  besides the answers its reading reads ([[CorrectionKeySource]]): read of the take's [[CorrectionSource]] by the
 *  orchestrator once, the round it is first met in -- the index's check of the stored correction's receipt, whether the
 *  shape is new -- so no round checks a receipt twice (each round of an inline ask is a key too: [[InlineAsker.Asked]]). */
private[agreement] sealed trait CorrectionKey[A] extends HeldAnswers.SourcedKey[A, CorrectionSource] {
  def readFrom(source: CorrectionSource): A
  final def readIn(source: CorrectionSource): A = readFrom(source)
}

/** The keys of a model take's correction ([[CorrectionKey]]). */
private[agreement] object CorrectionKeys {
  /** A correction read afresh ([[CorrectionReading.correctionOf]]) and what it still waits on, with its receipt. */
  type Read = Noted[(StoredCorrection, Option[Set[Question]])]

  /** Does the stored correction stand by the index: none of its TMDB reads filed since it was checked, or each filed one
   *  read again alike ([[VerdictIndex.clean]])? */
  case object Clean extends CorrectionKey[Boolean] { def readFrom(source: CorrectionSource): Boolean = source.clean }
  /** Is the take met in this shape for the first time ([[CorrectionSource.newShape]])? */
  case object NewShape extends CorrectionKey[Boolean] { def readFrom(source: CorrectionSource): Boolean = source.newShape }

  /** The families' questions what `read` waits on asks not tried yet, as `held` holds the memory's say, nor `asked`
   *  already: what an inline ask asks ([[CorrectionRounds.decided]]), every question's say read in one round. */
  def unasked(held: HeldAnswers, read: Read, asked: Set[Question]): Set[Question] = {
    val families = read.value._2.fold(Set.empty[Question])(_.collect { case family: Question.Family => family: Question })
    held.hold(families.map(HeldAnswers.Tried(_)))
    families.filterNot(question => held(HeldAnswers.Tried(question))) -- asked
  }
}
