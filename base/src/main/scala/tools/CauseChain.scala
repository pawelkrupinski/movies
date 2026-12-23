package tools

/** A failure and its causes, outermost first, at most `limit` of them: the chain `getCause` walks, bounded so a cyclic
 *  chain ends. What "did X sit anywhere in this failure" asks of. */
object CauseChain {
  def of(failure: Throwable, limit: Int): Iterator[Throwable] =
    Iterator.iterate(Option(failure))(_.flatMap(cause => Option(cause.getCause))).takeWhile(_.isDefined).flatten.take(limit)
}
