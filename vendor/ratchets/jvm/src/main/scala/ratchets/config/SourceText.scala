package ratchets.config

/** Reading Scala source text as characters, for the measures that blank or mask what is not code. */
private[ratchets] object SourceText {

  /** The end (past its closing mark, or the text's end when it never closes) of the block comment starting at `start`; Scala's
    * block comments nest.
    */
  def blockCommentEnd(text: String, start: Int): Int = {
    var depth = 0
    var i = start
    while (i < text.length)
      if (text.startsWith("/*", i)) { depth += 1; i += 2 }
      else if (text.startsWith("*/", i)) {
        depth -= 1; i += 2
        if (depth == 0) return i
      } else i += 1
    text.length
  }
}
