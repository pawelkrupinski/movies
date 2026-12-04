package services.identity.agreement

import scala.annotation.tailrec
import scala.util.control.ControlThrowable

import services.identity.vocabulary.{Answer, Question}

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
 * ([[VerdictKey]], [[CorrectionKey]]), and TMDB's and the venues' lookups ([[HeldLookups]]).
 */
final class HeldAnswers private (held: Map[HeldAnswers.Key[?], Any], asked: Int) {
  /** `key`'s answer as held; one not held yet ends the round. */
  def apply[A](key: HeldAnswers.Key[A]): A = {
    val read = after(key)
    held.getOrElse(read, throw HeldAnswers.Unheld(Seq(read))).asInstanceOf[A]
  }

  /** Each of `keys` held: those not held yet end the round together, read in one round -- a round of questions the
   *  decision knows it reads before it reads any of them (a resolve's searches, then its records). */
  def hold(keys: Iterable[HeldAnswers.Key[?]]): Unit = {
    val unheld = (if (asked == 0) keys.iterator else keys.iterator.map(after)).filterNot(held.contains).distinct.toSeq
    if (unheld.nonEmpty) throw HeldAnswers.Unheld(unheld)
  }

  /** Has each of `questions` been tried ([[HeldAnswers.Tried]]), all read in one round? A question each: a reading asks
   *  it of sets that overlap (a part's gaps, then all it asked), each question read once. */
  def allTried(questions: Iterable[Question]): Boolean = {
    hold(questions.map(HeldAnswers.Tried(_)))
    questions.forall(question => apply(HeldAnswers.Tried(question)))
  }

  /** These answers as a decision reads them once an inline ask's round `round` was made ([[InlineAsker]]): what the
   *  ask can change ([[HeldAnswers.AskedAgain]]) read again, the round's own, every other answer as held before. */
  def afterAsking(round: Int): HeldAnswers = new HeldAnswers(held, round)

  /** `key` as read after the inline ask's rounds made so far: the round's own when an ask can change it. */
  private def after(key: HeldAnswers.Key[?]): HeldAnswers.Key[?] = key match {
    case moving: HeldAnswers.AskedAgain[?, ?] if asked > 0 => HeldAnswers.AfterRound(moving, asked)
    case _                                                 => key
  }
}

object HeldAnswers {

  /** A question a decision reads, by the answer it gives: its orchestrator says how it is read. */
  trait Key[A]
  /** A question read of the source `S` of the decision reading it ([[readIn]]): a source that reads every such key
   *  answers a round of them without asking what each is. */
  trait SourcedKey[A, -S] extends Key[A] { def readIn(source: S): A }
  /** A question whose answer an inline ask can change ([[InlineAsker]]): a family's answer, a family's verdict, the
   *  question memory's say -- read again after each of its rounds ([[HeldAnswers.afterAsking]]). TMDB's and the venues'
   *  lookups, the posters and a cluster's candidates are not: an ask asks the families alone. */
  trait AskedAgain[A, -S] extends SourcedKey[A, S]
  /** `key` read once the inline ask's round `round` was made: read of its source as `key` is, then. */
  final case class AfterRound[A, -S](key: AskedAgain[A, S], round: Int) extends SourcedKey[A, S] {
    def readIn(source: S): A = key.readIn(source)
  }
  /** A question the apply's answers give ([[AgreementSnapshot]]). */
  trait SnapshotKey[A] extends SourcedKey[A, KeySource] {
    private[agreement] def readFrom(answers: AgreementSnapshot): A
    final def readIn(source: KeySource): A = readFrom(source.answers)
  }

  /** A question the apply's answers give that an inline ask can change ([[AskedAgain]]): a family's answer
   *  ([[FamilyKeys.FamilyKey]]). */
  trait AskedAgainSnapshotKey[A] extends SnapshotKey[A] with AskedAgain[A, KeySource]

  /** The TMDB film TMDB finds by IMDb id `imdb`. */
  final case class Found(imdb: String) extends SnapshotKey[Answer[Option[Int]]] {
    private[agreement] def readFrom(answers: AgreementSnapshot): Answer[Option[Int]] = answers.tmdbOf(imdb)
  }

  /** Has `question` been attempted: the question memory's say ([[KeySource.wasAttempted]]). */
  final case class Attempted(question: Question) extends AskedAgain[Boolean, KeySource] {
    def readIn(source: KeySource): Boolean = source.wasAttempted(question)
  }
  /** Has each of `questions` been tried ([[Tried]]): one key for the set, as a decision asks it of a wait's gaps alone
   *  (a stored correction's or a cluster's) -- a reading asks [[HeldAnswers.allTried]], a key a question. */
  final case class AllTried(questions: Set[Question]) extends AskedAgain[Boolean, KeySource] {
    def readIn(source: KeySource): Boolean = questions.forall(source.wasTried)
  }
  /** Has `question` been tried: answered, or attempted ([[KeySource.wasTried]], [[AgreementEvidence.tried]]). */
  final case class Tried(question: Question) extends AskedAgain[Boolean, KeySource] {
    def readIn(source: KeySource): Boolean = source.wasTried(question)
  }

  /** A read of `keys` before they were held: the round ends, and its orchestrator reads them, in this order. */
  final case class Unheld(keys: Seq[Key[?]]) extends ControlThrowable

  /** What `decide` comes to over the answers it reads, each read of its source by `read` once, the round it is first
   *  met in ([[HeldAnswers]]). `K`: the keys `read` reads -- a decision reading another is a fault of the code. */
  def decided[K <: Key[?], R](read: K => Any)(decide: HeldAnswers => R): R = rounds[K, R](_.map(read))(decide)._1

  /** [[decided]], each round's keys read by `readRound` together, their answers in the keys' order (a source that answers
   *  a round side by side: [[HeldLookups.fetched]]), with the answers it ended holding: exactly the ones it read, each by
   *  its key -- a decision's receipt. */
  def rounds[K <: Key[?], R](readRound: Seq[K] => Seq[Any])(decide: HeldAnswers => R): (R, Map[Key[?], Any]) = {
    @tailrec def round(held: Map[Key[?], Any]): (R, Map[Key[?], Any]) = attempt(decide, held) match {
      case Right(decision) => (decision, held)
      case Left(keys)      => round(held ++ keys.zip(readRound(keys.map(_.asInstanceOf[K]))))
    }
    round(Map.empty)
  }

  /** Each of `holds` made ([[HeldAnswers.hold]], or a reader's own holds over it): those not held yet end the round
   *  together, read in one round -- the rounds of questions a decision knows it reads side by side (each family's
   *  searches), one round for all instead of one each. */
  def holdTogether(holds: Iterable[() => Unit]): Unit = {
    val unheld = holds.toSeq.flatMap(hold => try { hold(); Nil } catch { case Unheld(keys) => keys }).distinct
    if (unheld.nonEmpty) throw Unheld(unheld)
  }

  /** A part of one decision decided ONCE however many rounds the decision takes: what it came to the first round it
   *  ended in, and the questions it noted then, by `K`. A part is a function of the answers it reads, and a later round
   *  holds each of them as the round it ended in did, so deciding it again comes to the same -- but a key a later part
   *  reads re-runs the whole decision, and with it each part before it (DE 2026-12-04: a take's synopsis, broadcast and
   *  catalogue read in its rounds took a quiet tick from 1.02 rounds a take to 1.29, its broadcast join decided 17 times
   *  a tick to 83, 22.7 MB to 38). Made for one decision, outside its rounds; a part that ends the round keeps nothing. */
  final class Once[K, A] {
    // a decision's own, one thread's: an immutable map, none made for a decision whose parts decide nothing
    private var decided = Map.empty[K, (A, Set[Question])]
    /** `part`'s answer for `key`, decided the first round it ends in, the questions it noted then noted in `asked` each
     *  round it is read. */
    def apply(key: K, asked: scala.collection.mutable.Set[Question])(part: scala.collection.mutable.Set[Question] => A): A = {
      val (answer, noted) = decided.getOrElse(key, {
        val noting   = scala.collection.mutable.Set.empty[Question]
        val decision = (part(noting), noting.toSet)
        decided += key -> decision
        decision
      })
      asked ++= noted
      answer
    }
  }

  private def attempt[R](decide: HeldAnswers => R, held: Map[Key[?], Any]): Either[Seq[Key[?]], R] =
    try Right(decide(new HeldAnswers(held, asked = 0))) catch { case Unheld(keys) => Left(keys) }
}
