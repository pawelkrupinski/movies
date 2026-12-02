package services.identity.agreement

import scala.annotation.tailrec
import scala.util.control.ControlThrowable

import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, CatalogueQuestion, Question, VoterFamily}

/**
 * ONE DECISION'S ANSWERS, GATHERED IN ROUNDS BEFORE IT DECIDES (docs/design/resolver-answer-snapshot.md, stage 4b): a
 * decision of the agreement stage reads its answers through these -- a value, no source behind it -- and a read of one
 * not held yet ends the round ([[HeldAnswers.Unheld]]). Its orchestrator ([[HeldAnswers.decided]]) then reads that one
 * of its source and decides again: compute-then-commit in rounds, as the resolver's own candidate rounds are.
 *
 * The decision is a function of what it reads, so each round reads the same answers as the last before the one it
 * stopped at: the answers a decision ends holding are exactly the ones it reads -- what reading them on first use read,
 * neither more (a decision that stops early reads no further) nor fewer. An answer is read of its source once, by the
 * orchestrator; a decision touches none.
 */
private[agreement] final class HeldAnswers private (held: Map[HeldAnswers.Key[?], Any]) {
  /** `key`'s answer as held; one not held yet ends the round. */
  def apply[A](key: HeldAnswers.Key[A]): A = held.getOrElse(key, throw HeldAnswers.Unheld(key)).asInstanceOf[A]
}

private[agreement] object HeldAnswers {

  /** A question a decision reads, by the answer it gives, and how the apply's answers give it ([[AgreementSnapshot]]). */
  sealed trait Key[A] { def readFrom(answers: AgreementSnapshot): A }

  /** One family's answer ([[FamilyAnswers]]), or whether it is fresh. */
  sealed trait FamilyKey[A] extends Key[A] {
    def family: VoterFamily
    def readFrom(answers: FamilyAnswers): A
    final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.families(family))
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
    def question: Question.Family = Question.Family(family, s"record|$id")
  }
  /** Is `family`'s answer to `question` (`record|<id>`, ...) still fresh ([[FamilyAnswers.fresh]])? */
  final case class Fresh(family: VoterFamily, question: String) extends FamilyKey[Boolean] {
    def readFrom(answers: FamilyAnswers): Boolean = answers.fresh(question)
  }

  /** One catalogue answer ([[CatalogueAnswers]]). */
  sealed trait CatalogueKey[A] extends Key[A] {
    def readFrom(catalogue: CatalogueAnswers): A
    final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.catalogue)
  }
  /** The catalogue ids a venue's page links. */
  final case class Linked(page: String) extends CatalogueKey[Answer[Seq[CatalogueId]]] {
    def readFrom(catalogue: CatalogueAnswers): Answer[Seq[CatalogueId]] = catalogue.linked(page)
    def question: Question = Question.Catalogue(CatalogueQuestion.Page(page))
  }
  /** The films a catalogue id maps to. */
  final case class Mapped(id: CatalogueId) extends CatalogueKey[Answer[Seq[CatalogueHit]]] {
    def readFrom(catalogue: CatalogueAnswers): Answer[Seq[CatalogueHit]] = catalogue.mapped(id)
    def question: Question = Question.Catalogue(CatalogueQuestion.Id(id))
  }

  /** The TMDB film TMDB finds by IMDb id `imdb`. */
  final case class Found(imdb: String) extends Key[Answer[Option[Int]]] {
    def readFrom(answers: AgreementSnapshot): Answer[Option[Int]] = answers.tmdbOf(imdb)
  }

  /** A read of `key` before it was held: the round ends, and its orchestrator reads it. */
  final case class Unheld(key: Key[?]) extends ControlThrowable

  /** What `decide` comes to over the answers it reads, each read of its source by `read` once, the round it is first
   *  met in ([[HeldAnswers]]). `K`: the keys `read` reads -- a decision reading another is a fault of the code. */
  def decided[K <: Key[?], R](read: K => Any)(decide: HeldAnswers => R): R = {
    @tailrec def round(held: Map[Key[?], Any]): R = attempt(decide, held) match {
      case Right(decision) => decision
      case Left(key)       => round(held.updated(key, read(key.asInstanceOf[K])))
    }
    round(Map.empty)
  }

  private def attempt[R](decide: HeldAnswers => R, held: Map[Key[?], Any]): Either[Key[?], R] =
    try Right(decide(new HeldAnswers(held))) catch { case Unheld(key) => Left(key) }
}
