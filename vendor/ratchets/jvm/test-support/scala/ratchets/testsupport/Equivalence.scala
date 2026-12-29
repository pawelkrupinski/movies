package ratchets.testsupport

import org.scalatest.Assertions

/** A REWRITE'S PROOF THAT IT CHANGED NOTHING: a frozen copy of the old code and
  * the new one read every input of a recorded corpus -- captured responses, fixtures, rows read from a database dump --
  * each reading rendered as lines (its outputs and its trace or refusal strings), and every input's lines must be
  * byte-identical. The frozen copy (test scope, self-contained: it must not call the new code) and the spec using this
  * go in the last commit of the rewrite.
  *
  * [[assertEquivalent]] proves the comparison can fail before trusting that it passes: the new side's reading of the
  * first input, deliberately broken (its first line changed), and then the frozen side's, must each be caught as a
  * mismatch. It refuses an empty corpus or one smaller than its `minimum` (a fixture that went missing), one function
  * handed as both sides, and a corpus whose every input reads the same (a reading that says nothing).
  *
  * Test-support source, not part of the measures: a consumer adds `jvm/test-support/scala` to its test sources and needs
  * ScalaTest there (see the README, "Test support").
  */
object Equivalence {

  /** One input the two sides read differently: each side's lines. */
  final case class Mismatch[I](input: I, frozen: Seq[String], current: Seq[String]) {

    /** The input, then the lines only the frozen side read (`was`) and only the new side did (`now`); both sides' lines
      * in full when they hold the same lines in another order or number.
      */
    def render(show: I => String): String = {
      val (was, now) = (frozen.filterNot(current.contains), current.filterNot(frozen.contains))
      val (shownWas, shownNow) = if (was.isEmpty && now.isEmpty) (frozen, current) else (was, now)
      s"\n  ${show(input)}\n    was ${shownWas.mkString("\n        ")}\n    now ${shownNow.mkString("\n        ")}"
    }
  }

  /** How many inputs were compared, how many distinct readings the new side gave, the first mismatches kept and how
    * many inputs mismatched in all.
    */
  final case class Verdict[I](compared: Int, distinct: Int, mismatches: Seq[Mismatch[I]], mismatched: Int)

  /** Both sides' readings of every input, compared line for line; the first `keep` mismatches kept. */
  def compare[I](
      inputs: Iterable[I],
      frozen: I => Seq[String],
      current: I => Seq[String],
      keep: Int = 5): Verdict[I] = {
    val readings = inputs.toSeq.map(input => (input, frozen(input), current(input)))
    val mismatches = readings.collect { case (input, was, now) if was != now => Mismatch(input, was, now) }
    Verdict(readings.size, readings.map(_._3).distinct.size, mismatches.take(keep), mismatches.size)
  }

  /** `reading` with its reading of `input` broken: the first line changed, or a line added where it read none. */
  def broken[I](reading: I => Seq[String], input: I)(using CanEqual[I, I]): I => Seq[String] = { i =>
    val lines = reading(i)
    if (i != input) lines
    else
      lines.headOption match {
        case Some(first) => (first + " <deliberately broken>") +: lines.tail
        case None        => Seq("<deliberately broken>")
      }
  }

  /** The proof's one assertion: `frozen` and `current` read every one of `inputs` (at least `minimum` of them, and at
    * least one) byte-identically, after the self-checks above. `show`: how a mismatch names its input. Returns the
    * verdict, for the spec's `info`.
    */
  def assertEquivalent[I](
      inputs: Iterable[I],
      frozen: I => Seq[String],
      current: I => Seq[String],
      minimum: Int,
      show: I => String = (i: I) => String.valueOf(i))(using CanEqual[I, I]): Verdict[I] = {
    val corpus = inputs.toSeq
    if (frozen eq current)
      Assertions.fail("the frozen side and the new one are the same function: it compares a side with itself")
    if (corpus.isEmpty || corpus.size < minimum)
      Assertions.fail(
        s"the corpus holds ${corpus.size} inputs, fewer than the ${math.max(minimum, 1)} it must: a fixture went missing?")
    val first = corpus.head
    Seq(
      "new" -> compare(Seq(first), frozen, broken(current, first)),
      "frozen" -> compare(Seq(first), broken(frozen, first), current)
    ).collect { case (side, verdict) if verdict.mismatched != 1 => side }.foreach { side =>
      Assertions.fail(
        s"the comparison missed the $side side's deliberately broken reading of ${show(first)}: it asserts nothing")
    }
    val verdict = compare(corpus, frozen, current)
    if (corpus.size > 1 && verdict.distinct < 2)
      Assertions.fail(s"every one of the ${corpus.size} inputs reads the same: the reading says nothing")
    if (verdict.mismatched > 0)
      Assertions.fail(
        s"${verdict.mismatched} of ${verdict.compared} inputs read differently:" +
          verdict.mismatches.map(_.render(show)).mkString)
    verdict
  }
}
