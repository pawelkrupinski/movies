package services.identity.agreement

import services.identity.vocabulary.Question

/** One question of a model take's CORRECTION as it is decided in rounds ([[HeldAnswers]], [[CorrectionRounds.decided]]):
 *  read of the take's [[CorrectionSource]] by the orchestrator once, the round it is first met in -- the index's check of
 *  the stored correction's receipt, the evidence read afresh, the families asked inline among them, so no round asks
 *  inline or checks a receipt twice. */
private[agreement] sealed trait CorrectionKey[A] extends HeldAnswers.Key[A] { def readFrom(source: CorrectionSource): A }

/** The keys of a model take's correction ([[CorrectionKey]]). */
private[agreement] object CorrectionKeys {
  /** A correction read afresh ([[CorrectionReading.correctionOf]]) and what it still waits on, with its receipt. */
  type Read = Noted[(StoredCorrection, Option[Set[Question]])]

  /** Does the stored correction stand by the index: none of its TMDB reads filed since it was checked, or each filed one
   *  read again alike ([[VerdictIndex.clean]])? */
  case object Clean extends CorrectionKey[Boolean] { def readFrom(source: CorrectionSource): Boolean = source.clean }
  /** Has each of `gaps` been attempted ([[AgreementEvidence.tried]])? */
  final case class AllTried(gaps: Set[Question]) extends CorrectionKey[Boolean] {
    def readFrom(source: CorrectionSource): Boolean = source.tried(gaps)
  }
  /** The families' questions among what a correction waits on (`waits`) not attempted yet: what its inline ask asks. */
  final case class Unasked(waits: Option[Set[Question]]) extends CorrectionKey[Set[Question]] {
    def readFrom(source: CorrectionSource): Set[Question] = source.unasked(waits)
  }
  /** Is the take met in this shape for the first time ([[CorrectionSource.newShape]])? */
  case object NewShape extends CorrectionKey[Boolean] { def readFrom(source: CorrectionSource): Boolean = source.newShape }
  /** The take's correction read afresh: decided in rounds of its own over TMDB's and the venues' lookups and the
   *  cluster's candidates as keys ([[CorrectionReading.read]]). */
  case object ReadAfresh extends CorrectionKey[Read] { def readFrom(source: CorrectionSource): Read = source.read() }
  /** The take's correction read afresh once the families `first` waits on (`asking`) were asked inline. */
  final case class AskedInline(first: Read, asking: Set[Question]) extends CorrectionKey[Read] {
    def readFrom(source: CorrectionSource): Read = source.askedInline(first, asking)
  }
}
