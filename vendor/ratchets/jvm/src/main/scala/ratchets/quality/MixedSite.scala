package ratchets.quality

/** One effect site: `path:line`, the class file method making the call, how it reaches IO, and its ENTRY -- the
  * source it reads or writes: the first adapter method on its path (`a.repo.OrderRepo#find`), else the last
  * production method before the IO call, else the IO call itself; empty in a file written before the entry column.
  * `stamping`: the entry is an ADAPTER's method that also performs other IO, so a clock read on its path is the
  * adapter's own per-operation stamp (a paced fetch's, a breaker's, a write's `touched` time), not the caller's unit
  * of work reading the time. `task`: `body` when the site's method is a lambda built as a `Runnable` or `Callable`
  * (what a scheduler or executor runs), `through` when its path runs into one: a task's reads are a unit of work of
  * their own, not the reads of whoever arms it. `operands`: what the call in `method` reads as receiver and
  * arguments, comma-joined (`L3,S:a.B.c,"text`, `?` unresolved; see [[MixedMethods.distinctWithinUnit]]), empty when none is resolved.
  * `dispatch`: `Polymorphic` when the call dispatches among two or more production implementations, and `reaches`
  * follows one of them -- not necessarily the one the caller's receiver is. `callee`: `path:line` of the overload the call runs when its first
  * method's name has two or more ([[MixedChains]] reaches that overload's reads alone), else empty. `branches`: where
  * the site sits in its method's control-flow graph ([[MixedSite.Branch]]): its own line in `method`, then the line
  * building `method` if it is a lambda, and so on outward. Two reads on exclusive lines of one method (the arms of a
  * `match`, an `if`'s two sides, or lambdas built there), or in two lambdas one combinator call runs at most one of
  * (an `Either.fold`'s sides), are no repeat.
  */
final case class MixedSite(
    path: String,
    line: Int,
    method: String,
    reaches: String,
    entry: String = "",
    stamping: Boolean = false,
    task: String = "",
    operands: String = "",
    dispatch: MixedSite.Dispatch = MixedSite.Dispatch.Single,
    callee: String = "",
    branches: Seq[MixedSite.Branch] = Nil) derives CanEqual

object MixedSite {

  /** How many production implementations a site's call may run: `Polymorphic` two or more, else `Single`. */
  enum Dispatch derives CanEqual { case Single, Polymorphic }

  /** `line` of the class file method `method`, its lines whose calls and lambdas no run of it executes together with
    * that line's, and -- where it builds a lambda one call of a combinator runs at most one of (an `Either.fold`'s side)
    * -- that lambda's `arm` (the effect sites file's `method@line=l1 l2 a<call>.<index>`, `;`-joined).
    */
  final case class Branch(method: String, line: Int, exclusive: Set[Int], arm: Option[Arm] = None) derives CanEqual {

    /** Whether no run of `method` executes this place and `other` (a place of the same method) both. */
    def excludes(other: Branch): Boolean =
      arm.zip(other.arm).exists { case (a, b) => a.call == b.call && a.index != b.index } ||
        line != other.line && exclusive(other.line)
  }

  /** A lambda's place among the alternatives of one combinator call: the call (its offset in the building method) and
    * the lambda's index among them.
    */
  final case class Arm(call: Int, index: Int)

  object Branch {
    private val ArmToken = "a(\\d+)\\.(\\d+)".r

    /** The branches of an effect sites file's column; a damaged entry is left out (and so is everything outward of it). */
    def parse(text: String): Seq[Branch] =
      text.split(';').toSeq.filter(_.nonEmpty).map { entry =>
        val (at, equals) = (entry.lastIndexOf('@'), entry.lastIndexOf('='))
        if (at < 0 || equals < at) None
        else {
          val tokens = entry.substring(equals + 1).split(' ').toSeq
          val arm = tokens.collectFirst { case ArmToken(call, index) => Arm(call.toInt, index.toInt) }
          entry.substring(at + 1, equals).toIntOption.map(line =>
            Branch(entry.substring(0, at), line, tokens.flatMap(_.toIntOption).toSet, arm))
        }
      }.takeWhile(_.nonEmpty).flatten
  }
}
