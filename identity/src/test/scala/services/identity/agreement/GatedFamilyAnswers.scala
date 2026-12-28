package services.identity.agreement

import services.identity.vocabulary.Answer

/** `inner`'s answers to the questions `open` lets through (`title|<text>`, ..., as [[FamilyKeys.AnswerKey.question]]
 *  names them), every other one not answered yet -- a gap until filed -- and not fresh. */
open class GatedFamilyAnswers(inner: FamilyAnswers, open: String => Boolean) extends ForwardingFamilyAnswers(inner) {
  override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = if open(key.question) then super.around(key) else Answer.Unknown
  override def fresh(question: String): Boolean = open(question) && super.fresh(question)
}
