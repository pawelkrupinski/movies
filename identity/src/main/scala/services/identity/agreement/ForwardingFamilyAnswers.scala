package services.identity.agreement

import services.identity.vocabulary.{Answer, VoterFamily}

/**
 * `inner`'s family answers, every question forwarded as asked: the base of a wrapper that changes how a family's answers
 * are read (holds them in a snapshot, records each read, counts or gates them) and leaves the rest as they were. Each
 * answer member -- `titled`, `directedBy`, `record` and `showing` -- goes through ONE hook, [[around]], handed the key
 * that names the question ([[FamilyKeys.AnswerKey]]: its `question` is `title|<text>`, ..., and its `readFrom` asks a
 * family), so none of them can be forgotten: a wrapper that hand-forwards them and leaves `showing` or `fresh` out
 * silently answers `Known(Nil)` or "fresh" instead of `inner`'s.
 *
 * `fresh` is forwarded as asked; a wrapper whose freshness differs overrides it.
 */
trait ForwardingFamilyAnswers(inner: FamilyAnswers) extends FamilyAnswers {
  def family: VoterFamily = inner.family

  /** The answer to the question `key` names: `inner`'s, unless a wrapper decides otherwise. */
  protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = key.readFrom(inner)

  final def titled(text: String): Answer[Seq[SourceHit]]           = around(FamilyKeys.Titled(family, text))
  final def directedBy(name: String): Answer[Seq[SourceHit]]       = around(FamilyKeys.Directed(family, name))
  final def record(id: String): Answer[Option[SourceRecord]]       = around(FamilyKeys.Record(family, id))
  final override def showing(venue: String): Answer[Seq[Showing]]  = around(FamilyKeys.Programme(family, venue))
  override def fresh(question: String): Boolean                    = inner.fresh(question)
}
