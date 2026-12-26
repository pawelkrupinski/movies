package services.identity.agreement

import services.identity.ReadEvent
import services.identity.vocabulary.Answer

/** `inner`'s family answers, each answer it gives reported to `onRead` as a [[ReadEvent.FamilyAnswered]] under the
 *  question that names it ([[FamilyKeys.AnswerKey.question]]). Its freshness is the trait's default, every answer fresh:
 *  a recording is never asked whether an answer is stale; what notes that asks `inner`. */
private[identity] final class RecordingAnswers(inner: FamilyAnswers, onRead: ReadEvent.FamilyAnswered => Unit) extends ForwardingFamilyAnswers(inner) {
  override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = {
    val answer = super.around(key)
    onRead(ReadEvent.FamilyAnswered(key.question, answer))
    answer
  }
  override def fresh(question: String): Boolean = true // never asked: see above
}
