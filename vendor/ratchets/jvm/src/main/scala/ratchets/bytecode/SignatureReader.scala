package ratchets.bytecode

/** A recursive-descent reader of ONE descriptor or generic signature `s`: the classes it names (internal names, `a/b/C`;
  * an inner class of a generic outer, `La/Outer<TT;>.Inner;`, as `a/Outer$Inner`). Type variables, primitives and wildcards
  * name none. A reader is used once: it holds the cursor.
  */
private[bytecode] final class SignatureReader(s: String) {
  private var i = 0
  private val out = Seq.newBuilder[String]

  def types: Seq[String] = {
    if (at('<')) formalParameters()
    while (i < s.length) reference()
    out.result()
  }

  private def at(c: Char): Boolean = i < s.length && s.charAt(i) == c

  private def until(stops: String): String = {
    val from = i
    while (i < s.length && stops.indexOf(s.charAt(i)) < 0) i += 1
    s.substring(from, i)
  }

  /** Formal type parameters: `<Name:ClassBound:InterfaceBound...>`. */
  private def formalParameters(): Unit = {
    i += 1
    while (i < s.length && !at('>')) {
      val _ = until(":")
      while (at(':')) { i += 1; if (at('L') || at('T') || at('[')) reference() }
    }
    i += 1
  }

  private def arguments(): Unit = {
    i += 1
    while (i < s.length && !at('>')) { if (at('+') || at('-')) i += 1; if (at('*')) i += 1 else reference() }
    i += 1
  }

  private def reference(): Unit =
    if (at('L')) classType()
    else if (at('T')) { val _ = until(";"); i += 1 }
    else if (at('[')) { i += 1; reference() }
    else i += 1

  /** A class type: its name, its type arguments, then each inner class after a `.`. */
  private def classType(): Unit = {
    i += 1
    var name: String = until(";<.")
    out += name
    if (at('<')) arguments()
    while (at('.')) {
      i += 1
      name = name + "$" + until(";<.")
      out += name
      if (at('<')) arguments()
    }
    i += 1
  }
}
