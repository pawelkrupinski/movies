package services.identity.agreement

import services.identity.vocabulary.Answer

/** `inner`'s answers with every record not yet answered: a family whose searches answer and whose records are still to come. */
final class RecordsPendingFamilyAnswers(inner: FamilyAnswers) extends ForwardingFamilyAnswers(inner) {
  override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = key match {
    case _: FamilyKeys.Record => Answer.Unknown
    case _                    => super.around(key)
  }
}
