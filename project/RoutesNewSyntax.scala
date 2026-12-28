package kinowo.build

import java.io.File
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

/**
 * Keeps Play's generated routes sources under `-source:future`. The routes compiler writes old syntax on every build, which
 * the flag refuses and which a hand edit could not fix (the file is regenerated), so the routes task's own output is
 * rewritten after it runs, the same code in the new syntax: `if(c) a else b` takes its `then`, `import a._` is `import a.*`
 * and the reverse router's `implicit lazy val` is a `given`. Only those are rewritten (a new construct the generator emits
 * fails the build naming the route); ours stay under the flag as written.
 */
object RoutesNewSyntax {

  /** `file`, a generated routes source, rewritten in place when it holds old syntax. */
  def pinned(file: File): File = {
    val text    = new String(Files.readAllBytes(file.toPath), UTF_8)
    val rewrite = rewritten(text)
    if (rewrite != text) Files.write(file.toPath, rewrite.getBytes(UTF_8))
    file
  }

  /** `text` in the new syntax, as the header says. */
  def rewritten(text: String): String =
    thenAdded(text)
      .replaceAll("(?m)^(import .+)\\._$", "$1.*")
      .replace("implicit lazy val _rrc = ", "given _rrc: play.core.routing.ReverseRouteContext = ")

  /** `text` with every `if (cond)` (spaced or not) followed by `then`, the condition's parentheses matched around any string or nested `if(`. */
  def thenAdded(text: String): String = {
    val out = new StringBuilder
    var i   = 0
    while (i < text.length) {
      val open = conditionOpen(text, i)
      if (open >= 0) {
        val close = closing(text, open)
        out ++= text.substring(i, open + 1) ++= thenAdded(text.substring(open + 1, close)) ++= ")"
        if (!text.startsWith(" then", close + 1)) out ++= " then"
        i = close + 1
      } else if (text.startsWith("\"\"\"", i)) {
        val end = text.indexOf("\"\"\"", i + 3) + 3
        out ++= text.substring(i, end)
        i = end
      } else if (text.charAt(i) == '"') {
        val end = stringEnd(text, i)
        out ++= text.substring(i, end)
        i = end
      } else {
        out += text.charAt(i)
        i += 1
      }
    }
    out.toString
  }

  /** The index of the `(` opening the condition of an `if` at `at` (spaces allowed before it), or -1 where `at` starts no such `if`. */
  private def conditionOpen(text: String, at: Int): Int = {
    val word = at == 0 || !(text.charAt(at - 1).isLetterOrDigit || text.charAt(at - 1) == '_')
    if (!word || !text.startsWith("if", at)) -1
    else {
      var j = at + 2
      while (j < text.length && text.charAt(j) == ' ') j += 1
      if (j < text.length && text.charAt(j) == '(') j else -1
    }
  }

  /** The index just past a regular string literal that opens at `from`. */
  private def stringEnd(text: String, from: Int): Int = {
    var j = from + 1
    while (text.charAt(j) != '"') j += (if (text.charAt(j) == '\\') 2 else 1)
    j + 1
  }

  /** The index of the `)` closing the `(` at `open`, strings skipped. */
  private def closing(text: String, open: Int): Int = {
    var depth = 0
    var j     = open
    var found = -1
    while (found < 0) {
      val c = text.charAt(j)
      if (text.startsWith("\"\"\"", j)) j = text.indexOf("\"\"\"", j + 3) + 3
      else if (c == '"') j = stringEnd(text, j)
      else {
        if (c == '(') depth += 1
        else if (c == ')') { depth -= 1; if (depth == 0) found = j }
        j += 1
      }
    }
    found
  }
}
