package services.identity.agreement

import scala.annotation.tailrec
import scala.util.control.ControlThrowable

import services.identity.vocabulary.Answer

/**
 * ONE DECISION'S ANSWERS, GATHERED IN ROUNDS BEFORE IT DECIDES (docs/design/resolver-answer-snapshot.md, stage 4b): a
 * decision of the agreement stage reads its answers through these -- a value, no source behind it -- and a read of one
 * not held yet ends the round ([[HeldAnswers.Unheld]]) -- or a round of them the decision knows it reads together
 * ([[HeldAnswers.hold]]). Its orchestrator ([[HeldAnswers.decided]]) then reads those of its source and decides again: compute-then-commit in rounds, as the resolver's own candidate rounds are.
 *
 * The decision is a function of what it reads, so each round reads the same answers as the last before the one it
 * stopped at: the answers a decision ends holding are exactly the ones it reads -- what reading them on first use read,
 * neither more (a decision that stops early reads no further) nor fewer. An answer is read of its source once, by the
 * orchestrator; a decision touches none. The keys: [[FamilyKeys]] (a family's answers, and a family's resolve's venue
 * pages), [[CatalogueKeys]] (the
 * catalogue's), [[HeldAnswers.Found]] (TMDB's finds), and a cluster's verdict's and a model take's correction's own
 * ([[VerdictKey]], [[CorrectionKey]]).
 */
final class HeldAnswers private (held: Map[HeldAnswers.Key[?], Any]) {
  /** `key`'s answer as held; one not held yet ends the round. */
  def apply[A](key: HeldAnswers.Key[A]): A = held.getOrElse(key, throw HeldAnswers.Unheld(Seq(key))).asInstanceOf[A]

  /** Each of `keys` held: those not held yet end the round together, read in one round -- a round of questions the
   *  decision knows it reads before it reads any of them (a resolve's searches, then its records). */
  def hold(keys: Iterable[HeldAnswers.Key[?]]): Unit = {
    val unheld = keys.iterator.filterNot(held.contains).distinct.toSeq
    if (unheld.nonEmpty) throw HeldAnswers.Unheld(unheld)
  }
}

object HeldAnswers {

  /** A question a decision reads, by the answer it gives: its orchestrator says how it is read. */
  trait Key[A]
  /** A question the apply's answers give ([[AgreementSnapshot]]). */
  trait SnapshotKey[A] extends Key[A] { private[agreement] def readFrom(answers: AgreementSnapshot): A }

  /** The TMDB film TMDB finds by IMDb id `imdb`. */
  final case class Found(imdb: String) extends SnapshotKey[Answer[Option[Int]]] {
    private[agreement] def readFrom(answers: AgreementSnapshot): Answer[Option[Int]] = answers.tmdbOf(imdb)
  }

  /** A read of `keys` before they were held: the round ends, and its orchestrator reads them, in this order. */
  final case class Unheld(keys: Seq[Key[?]]) extends ControlThrowable

  /** What `decide` comes to over the answers it reads, each read of its source by `read` once, the round it is first
   *  met in ([[HeldAnswers]]). `K`: the keys `read` reads -- a decision reading another is a fault of the code. */
  def decided[K <: Key[?], R](read: K => Any)(decide: HeldAnswers => R): R = holding(read)(decide)._1

  /** [[decided]], with the answers it ended holding: exactly the ones it read, each by its key -- a decision's receipt. */
  def holding[K <: Key[?], R](read: K => Any)(decide: HeldAnswers => R): (R, Map[Key[?], Any]) = {
    @tailrec def round(held: Map[Key[?], Any]): (R, Map[Key[?], Any]) = attempt(decide, held) match {
      case Right(decision) => (decision, held)
      case Left(keys)      => round(held ++ keys.map(key => key -> read(key.asInstanceOf[K])))
    }
    round(Map.empty)
  }

  private def attempt[R](decide: HeldAnswers => R, held: Map[Key[?], Any]): Either[Seq[Key[?]], R] =
    try Right(decide(new HeldAnswers(held))) catch { case Unheld(keys) => Left(keys) }
}
