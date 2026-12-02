package services.identity.agreement

import services.identity.ReadEvent
import services.identity.vocabulary.{Answer, VoterFamily}

/** `inner`'s family answers, each answer it gives reported to `onRead` as a [[ReadEvent.FamilyAnswered]] under the
 *  question that names it ([[FamilyKeys.AnswerKey.question]]). Its freshness is the default's: a
 *  recording is never asked whether an answer is stale; what notes that asks `inner`. */
private[identity] final class RecordingAnswers(inner: FamilyAnswers, onRead: ReadEvent => Unit) extends FamilyAnswers {
  val family: VoterFamily = inner.family
  private def noted[A](question: String, answer: Answer[A]): Answer[A] = { onRead(ReadEvent.FamilyAnswered(question, answer)); answer }
  def titled(text: String): Answer[Seq[SourceHit]]     = noted(FamilyKeys.Titled(family, text).question, inner.titled(text))
  def directedBy(name: String): Answer[Seq[SourceHit]] = noted(FamilyKeys.Directed(family, name).question, inner.directedBy(name))
  def record(id: String): Answer[Option[SourceRecord]] = noted(FamilyKeys.Record(family, id).question, inner.record(id))
  override def showing(venue: String): Answer[Seq[Showing]] = noted(FamilyKeys.Programme(family, venue).question, inner.showing(venue))
}
