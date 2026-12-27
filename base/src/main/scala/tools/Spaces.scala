package tools

/** Padding as a scraped site writes it: Java's `trim` and `Character.isWhitespace` leave the no-break spaces (`&nbsp;` U+00A0,
 *  U+2007, U+202F) in place, so a field of only `&nbsp;` read as present. A space here is any whitespace or Unicode space separator. */
object Spaces {

  def isSpace(c: Char): Boolean = c.isWhitespace || c.isSpaceChar

  extension (text: String)
    /** `text` without its leading and trailing spaces, no-break ones included. */
    def trimmed: String = {
      val from = text.indexWhere(!isSpace(_))
      if from < 0 then "" else text.substring(from, text.lastIndexWhere(!isSpace(_)) + 1)
    }

    /** `text` with each no-break or other space separator (U+00A0, U+2007, U+202F, ...) a plain space, its other characters and its
     *  length kept: a scraped string a caller reads by `\s` or splits on ' '. */
    def withPlainSpaces: String = text.map(c => if c.isSpaceChar then ' ' else c)
}
