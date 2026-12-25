package tools

import scala.util.matching.Regex

/** `rx"""..."""`: a regular expression written as `raw"""...""".r` is (no escape processing, so `\d` stays `\d`), whose
 *  interpolated pieces are Strings only: a piece of a pattern is pattern text, never a value whose toString happens to
 *  fit. `raw` takes `Any*`, so a misplaced Int or Regex compiled silently there. */
object RegexText {
  extension (context: StringContext)
    def rx(pieces: String*): Regex =
      context.parts.zipAll(pieces, "", "").map((part, piece) => part + piece).mkString.r
}
