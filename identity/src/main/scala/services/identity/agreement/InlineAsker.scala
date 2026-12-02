package services.identity.agreement

import scala.collection.mutable

import services.identity.vocabulary.Question

/**
 * The agreement stage's INLINE ASKS (`askNow`): a cluster, or a model take's correction, met in a SHAPE (its listings'
 * digest) for the first time since the stage started — past its first pass, which meets every cluster — has its families
 * asked now, on the applying thread, so its first take reads their answers (docs/design/identity-questions.md, step 3).
 * Each shape is asked so once, whichever key names its cluster — a key only names (docs/design/identity-no-drift.md,
 * "One dependency index"): [[asked]] keeps the shapes asked, while a cluster of that shape is met.
 */
private[agreement] final class InlineAsker(askNow: AgreementStage.AskNow, refetched: Set[Question] => Unit,
                                           stopwatch: tools.Stopwatch = tools.Stopwatch.System) {
  /** Whether the apply under way is the stage's first: the one that meets every cluster, and asks none inline. */
  var firstPass: Boolean = true
  /** The SHAPES whose families were asked inline. */
  val asked = mutable.HashSet.empty[Long]

  /** May the SHAPE `digest` be asked inline: an inline ask is wired, the first pass is over, no verdict of that shape is
   *  `held` and no inline ask has met it yet? */
  def mayAsk(digest: Long, held: Boolean): Boolean =
    (askNow ne AgreementStage.AskNow.Never) && !firstPass && !held && !asked(digest)

  /** The INLINE ASK of a cluster or a take's correction met in a new shape: `first`, read, asks `firstAsking` now, reads
   *  again, and asks what that read leads to (`asking`, given what was asked) — a round each, asking only what no round
   *  before did, all rounds within [[AgreementStage.AskNowWithin]] (a duration, timed by `stopwatch`) and at most [[AgreementStage.InlineRounds]] of them.
   *  What the last read came to; a question still open there is handed to the queue as every other is. Each round is the
   *  apply's own fetch: what it asked is read again (`refetched`, [[AgreementSnapshot.refetched]]), every other answer as
   *  the apply read it. */
  def askedInline[A](first: A, firstAsking: Set[Question])(read: () => A)(asking: (A, Set[Question]) => Set[Question]): A = {
    val started = stopwatch.start()
    var rounds  = InlineAsker.Rounds(first, firstAsking)
    var due     = rounds.due(started.millis)
    while (due.isDefined) {
      due.foreach(askNow(rounds.next, _))
      refetched(rounds.next)
      rounds = rounds.read(read(), asking)
      due    = rounds.due(started.millis)
    }
    rounds.now
  }
}

private[agreement] object InlineAsker {
  /** Where an inline ask's rounds are: what the last read came to (`now`), the questions the next round asks, those all
   *  rounds before it asked, and how many there were. */
  final case class Rounds[A](now: A, next: Set[Question], asked: Set[Question] = Set.empty, count: Int = 0) {
    /** How long the next round may wait on its asks, `elapsed` milliseconds into the rounds: none once nothing is left to
     *  ask, [[AgreementStage.InlineRounds]] were made, or [[AgreementStage.AskNowWithin]] is spent. */
    def due(elapsed: Long): Option[scala.concurrent.duration.FiniteDuration] = {
      val within = AgreementStage.AskNowWithin.toMillis
      Option.when(next.nonEmpty && count < AgreementStage.InlineRounds && elapsed < within)(
        scala.concurrent.duration.Duration(within - elapsed, java.util.concurrent.TimeUnit.MILLISECONDS))
    }
    /** The round made: what `read` came to after it, and what that leads to `asking` -- given everything asked so far. */
    def read(read: A, asking: (A, Set[Question]) => Set[Question]): Rounds[A] = {
      val askedNow = asked ++ next
      Rounds(read, asking(read, askedNow), askedNow, count + 1)
    }
  }
}
