package services.identity.agreement

import scala.annotation.tailrec
import scala.collection.mutable

import services.identity.vocabulary.Question

/**
 * The agreement stage's INLINE ASKS (`askNow`): a cluster, or a model take's correction, met in a SHAPE (its listings'
 * digest) for the first time since the stage started — past its first pass, which meets every cluster — has its families
 * asked now, on the applying thread, so its first take reads their answers (docs/design/identity-questions.md, step 3).
 * Each shape is asked so once, whichever key names its cluster — a key only names (docs/design/identity-no-drift.md,
 * "One dependency index"): [[asked]] keeps the shapes asked, while a cluster of that shape is met.
 */
private[agreement] final class InlineAsker(askNow: AgreementStage.AskNow, refetched: Set[Question] => Unit) {
  /** Whether the apply under way is the stage's first: the one that meets every cluster, and asks none inline. */
  var firstPass: Boolean = true
  /** The SHAPES whose families were asked inline. */
  val asked = mutable.HashSet.empty[Long]

  /** May the SHAPE `digest` be asked inline: an inline ask is wired, the first pass is over, no verdict of that shape is
   *  `held` and no inline ask has met it yet? */
  def mayAsk(digest: Long, held: Option[StoredVerdict]): Boolean =
    (askNow ne AgreementStage.AskNow.Never) && !firstPass && held.isEmpty && !asked(digest)

  /** One decision's inline ask as its orchestrator makes it, a round a key ([[InlineAsker.Asked]]): `begin` told what
   *  its first round asks as it is made, the rounds timed from then. */
  def asking(begin: Set[Question] => Unit): InlineAsker.Source = new InlineAsker.Source {
    private var elapsed: () => Long = () => 0L
    def askedInline(count: Int, next: Set[Question]): Boolean = {
      if count == 0 then { begin(next); elapsed = started() }
      round(count, next, elapsed())
    }
  }

  /** An inline ask's clock, started now: the milliseconds since, by the asks' own stopwatch (none: always 0). */
  private def started(): () => Long = {
    val started = askNow.timedBy.map(_.start())
    () => started.fold(0L)(_.millis)
  }

  /** The inline ask's round `count`: `next` asked now when it is due, `elapsed` milliseconds into the rounds -- all
   *  rounds within [[AgreementStage.AskNowWithin]] and at most [[AgreementStage.InlineRounds]] of them
   *  ([[InlineAsker.due]]). Each round is the apply's own fetch: what it asked is read again (`refetched`,
   *  [[AgreementSnapshot.refetched]]), every other answer as the apply read it. Whether it was made. */
  private def round(count: Int, next: Set[Question], elapsed: Long): Boolean = InlineAsker.due(next, count, elapsed) match {
    case Some(within) => askNow(next, within); refetched(next); true
    case None         => false
  }
}

private[agreement] object InlineAsker {
  /** What answers a decision's inline ask's rounds ([[Asked]]): its source. */
  trait Source { def askedInline(count: Int, next: Set[Question]): Boolean }
  /** A decision's source that answers its inline ask's rounds with the ask it made ([[InlineAsker.asking]]), each source
   *  naming only what its first round notes. */
  trait Asking extends Source {
    protected def asking: Source
    final def askedInline(count: Int, next: Set[Question]): Boolean = asking.askedInline(count, next)
  }
  /** The inline ask's round `count`, asking `next`: was it made -- the families asked now, the answers it can change read
   *  again from the round after it ([[HeldAnswers.afterAsking]])? Read of the decision's source ([[asking]]). */
  final case class Asked(count: Int, next: Set[Question]) extends HeldAnswers.SourcedKey[Boolean, Source] {
    def readIn(source: Source): Boolean = source.askedInline(count, next)
  }

  /** The INLINE ASK of a cluster, or of a take's correction, met in a new shape, decided in its decision's rounds: from
   *  `rounds`' first read, each round's asks made by the orchestrator ([[Asked]]), then `read` again over what they can
   *  change ([[HeldAnswers.afterAsking]]: the families' answers and verdicts, the memory's say; TMDB's and the venues'
   *  lookups, the posters and the candidates as held), and what that leads to `asking` (given everything asked so far)
   *  asked the next round, asking only what no round before did, until none is made. What the last read came to, and
   *  the answers as held after the last round; a question still open there is handed to the queue as every other is. */
  @tailrec def decided[A](held: HeldAnswers, rounds: Rounds[A])(read: HeldAnswers => A,
                                                               asking: (HeldAnswers, A, Set[Question]) => Set[Question]): (A, HeldAnswers) =
    // nothing left to ask makes no round past the first (the first, made, notes its shape as asked inline)
    if (rounds.count > 0 && rounds.next.isEmpty) || !held(Asked(rounds.count, rounds.next)) then (rounds.now, held)
    else {
      val after = held.afterAsking(rounds.count + 1)
      decided(after, rounds.read(read(after), asking(after, _, _)))(read, asking)
    }

  /** Where an inline ask's rounds are: what the last read came to (`now`), the questions the next round asks, those all
   *  rounds before it asked, and how many there were. */
  final case class Rounds[A](now: A, next: Set[Question], asked: Set[Question] = Set.empty, count: Int = 0) {
    /** How long the next round may wait on its asks, `elapsed` milliseconds into the rounds ([[InlineAsker.due]]). */
    def due(elapsed: Long): Option[scala.concurrent.duration.FiniteDuration] = InlineAsker.due(next, count, elapsed)
    /** The round made: what `read` came to after it, and what that leads to `asking` -- given everything asked so far. */
    def read(read: A, asking: (A, Set[Question]) => Set[Question]): Rounds[A] = {
      val askedNow = asked ++ next
      Rounds(read, asking(read, askedNow), askedNow, count + 1)
    }
  }

  /** How long the round `count` asking `next` may wait on its asks, `elapsed` milliseconds into the rounds: none once
   *  nothing is left to ask, [[AgreementStage.InlineRounds]] were made, or [[AgreementStage.AskNowWithin]] is spent. */
  def due(next: Set[Question], count: Int, elapsed: Long): Option[scala.concurrent.duration.FiniteDuration] = {
    val within = AgreementStage.AskNowWithin.toMillis
    Option.when(next.nonEmpty && count < AgreementStage.InlineRounds && elapsed < within)(
      scala.concurrent.duration.Duration(within - elapsed, java.util.concurrent.TimeUnit.MILLISECONDS))
  }
}
