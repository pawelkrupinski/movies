package services.identity.agreement

import services.identity.vocabulary.Answer

/** `inner`'s answers, `onAsk` told of each question before it is answered: what a spec counts, notes or meets on. */
open class CountedFamilyAnswers(inner: FamilyAnswers, onAsk: FamilyKeys.AnswerKey[?] => Unit) extends ForwardingFamilyAnswers(inner) {
  override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = { onAsk(key); super.around(key) }
}

object CountedFamilyAnswers {
  /** `families`, each counting in `onAsk` every question put to it. */
  def each(families: Map[services.identity.vocabulary.VoterFamily, FamilyAnswers], onAsk: () => Unit): Map[services.identity.vocabulary.VoterFamily, FamilyAnswers] =
    families.map { case (family, answers) => family -> new CountedFamilyAnswers(answers, _ => onAsk()) }
}
