package ratchets.quality

import scala.quoted.*

/** What the TASTy kinds read of a call, in one place. */
private[quality] object TastyCalls {

  /** A call's function, its type arguments dropped, and the arguments of all its lists, in order. */
  def flattened(using quotes: Quotes)(call: quotes.reflect.Term): (quotes.reflect.Term, List[quotes.reflect.Term]) = {
    import quotes.reflect.*
    call match {
      case Apply(function, arguments) =>
        val (first, before) = flattened(function)
        (first, before ++ arguments)
      case TypeApply(function, _)     => flattened(function)
      case other                      => (other, Nil)
    }
  }
}
