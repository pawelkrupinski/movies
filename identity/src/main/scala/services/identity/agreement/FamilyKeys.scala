package services.identity.agreement

import services.identity.vocabulary.{Answer, VoterFamily}

/** A family's answers as a decision reads them ([[HeldAnswers]], [[FamilyKeys.Read]]): each question a key -- read by a
 *  family's own resolve too, beside the venues' pages ([[FamilyResolveKeys]]). */
object FamilyKeys {
  /** One family's answer ([[FamilyAnswers]]), or whether it is fresh. */
  sealed trait FamilyKey[A] extends HeldAnswers.AskedAgainSnapshotKey[A] with FamilyResolveKeys.ResolveKey[A] {
    def family: VoterFamily
    def readFrom(answers: FamilyAnswers): A
    final def readFrom(source: FamilyResolveKeys.Source): A = readFrom(source.answers)
    private[agreement] final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.families(family))
  }
  /** One of a family's answers, by the question a receipt names it by (`title|<text>`, `director|<name>`,
   *  `record|<id>`, `showing|<venue>`: [[FamilyAnswers.fresh]]). */
  sealed trait AnswerKey[A] extends FamilyKey[Answer[A]] { def question: String }
  /** The films `family`'s search of the title `text` names. */
  final case class Titled(family: VoterFamily, text: String) extends AnswerKey[Seq[SourceHit]] {
    def readFrom(answers: FamilyAnswers): Answer[Seq[SourceHit]] = answers.titled(text)
    def question: String = s"title|$text"
  }
  /** The films `family`'s search of the person `name` names as directed by them. */
  final case class Directed(family: VoterFamily, name: String) extends AnswerKey[Seq[SourceHit]] {
    def readFrom(answers: FamilyAnswers): Answer[Seq[SourceHit]] = answers.directedBy(name)
    def question: String = s"director|$name"
  }
  /** The films `family`'s site lists `venue` screening ([[FamilyAnswers.showing]]). */
  final case class Programme(family: VoterFamily, venue: String) extends AnswerKey[Seq[Showing]] {
    def readFrom(answers: FamilyAnswers): Answer[Seq[Showing]] = answers.showing(venue)
    def question: String = s"showing|$venue"
  }
  /** `family`'s record of its film `id`. */
  final case class Record(family: VoterFamily, id: String) extends AnswerKey[Option[SourceRecord]] {
    def readFrom(answers: FamilyAnswers): Answer[Option[SourceRecord]] = answers.record(id)
    def question: String = s"record|$id"
  }
  /** Is `family`'s answer to `question` (`record|<id>`, ...) still fresh ([[FamilyAnswers.fresh]])? */
  final case class Fresh(family: VoterFamily, question: String) extends FamilyKey[Boolean] {
    def readFrom(answers: FamilyAnswers): Boolean = answers.fresh(question)
  }

  /** A batched read of family keys, their answers in the keys' order: the apply's answers, or what a decision holds. */
  type Read = [A] => Seq[FamilyKey[A]] => Seq[A]
}
