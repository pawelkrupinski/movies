package tools

/** An attempt whose failure is not the caller's concern: a warm-up that may be refused, a cleanup that may be late.
 *  The next real read tells whether it mattered. Only `Exception`s are swallowed; errors still propagate. */
object BestEffort {
  def apply(attempt: => Any): Unit =
    try attempt catch { case _: Exception => () }
}
