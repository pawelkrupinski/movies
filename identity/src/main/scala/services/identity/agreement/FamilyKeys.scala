package services.identity.agreement

import services.identity.vocabulary.{Answer, VoterFamily}

/** A family's answers as a decision reads them in rounds ([[HeldAnswers]]): each question a key, and [[FamilyKeys.Held]]
 *  one family's of them held. */
object FamilyKeys {
  /** One family's answer ([[FamilyAnswers]]), or whether it is fresh. */
  sealed trait FamilyKey[A] extends HeldAnswers.SnapshotKey[A] {
    def family: VoterFamily
    def readFrom(answers: FamilyAnswers): A
    private[agreement] final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.families(family))
  }
  /** The films `family`'s search of the title `text` names. */
  final case class Titled(family: VoterFamily, text: String) extends FamilyKey[Answer[Seq[SourceHit]]] {
    def readFrom(answers: FamilyAnswers): Answer[Seq[SourceHit]] = answers.titled(text)
  }
  /** The films `family`'s site lists `venue` screening ([[FamilyAnswers.showing]]). */
  final case class Programme(family: VoterFamily, venue: String) extends FamilyKey[Answer[Seq[Showing]]] {
    def readFrom(answers: FamilyAnswers): Answer[Seq[Showing]] = answers.showing(venue)
  }
  /** `family`'s record of its film `id`. */
  final case class Record(family: VoterFamily, id: String) extends FamilyKey[Answer[Option[SourceRecord]]] {
    def readFrom(answers: FamilyAnswers): Answer[Option[SourceRecord]] = answers.record(id)
  }
  /** Is `family`'s answer to `question` (`record|<id>`, ...) still fresh ([[FamilyAnswers.fresh]])? */
  final case class Fresh(family: VoterFamily, question: String) extends FamilyKey[Boolean] {
    def readFrom(answers: FamilyAnswers): Boolean = answers.fresh(question)
  }

  /** `family`'s answers `held`, by its own questions. */
  final class Held(val family: VoterFamily, held: HeldAnswers) {
    def programme(venue: String): Answer[Seq[Showing]]  = held(Programme(family, venue))
    def record(id: String): Answer[Option[SourceRecord]] = held(Record(family, id))
    def titled(text: String): Answer[Seq[SourceHit]]     = held(Titled(family, text))
  }

  /** What `decide` comes to over `answers`' family's answers it reads, each read of `answers` once ([[HeldAnswers.decided]]). */
  def decided[R](answers: FamilyAnswers)(decide: Held => R): R =
    HeldAnswers.decided[FamilyKey[?], R](_.readFrom(answers))(held => decide(new Held(answers.family, held)))

  /** What `decide` comes to over the families' answers in `answers` it reads, each family's [[Held]], each answer read
   *  of `answers` once ([[HeldAnswers.decided]]). */
  private[agreement] def decidedOver[R](answers: AgreementSnapshot)(decide: (VoterFamily => Held) => R): R =
    HeldAnswers.decided[FamilyKey[?], R](_.readFrom(answers))(held => decide(new Held(_, held)))
}
