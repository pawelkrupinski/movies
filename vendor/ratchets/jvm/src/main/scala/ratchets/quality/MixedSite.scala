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
  * method's name has two or more ([[MixedChains]] reaches that overload's reads alone), else empty.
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
    callee: String = "")

object MixedSite {

  /** How many production implementations a site's call may run: `Polymorphic` two or more, else `Single`. */
  enum Dispatch { case Single, Polymorphic }
}
