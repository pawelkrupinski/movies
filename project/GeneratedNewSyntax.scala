package kinowo.build

import java.io.File
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

/**
 * Keeps Play's generated routes and Twirl's generated template sources under `-source:future`. The routes compiler writes old syntax on every build, which
 * the flag refuses and which a hand edit could not fix (the file is regenerated), so the routes task's own output is
 * rewritten after it runs, the same code in the new syntax: `if(c) a else b` takes its `then`, `import a._` is `import a.*`
 * an implicit parameter list of a template's `apply` is `using` and the reverse router's `implicit lazy val` is a `given`. Only those are rewritten (a new construct the generator emits
 * fails the build naming the route); ours stay under the flag as written.
 */
object GeneratedNewSyntax {

  /** `file`, a generated routes source, rewritten in place when it holds old syntax. */
  def pinned(file: File): File = {
    val text    = new String(Files.readAllBytes(file.toPath), UTF_8)
    val rewrite = rewritten(text)
    if (rewrite != text) Files.write(file.toPath, rewrite.getBytes(UTF_8))
    file
  }

  /**
   * `names`, sources of the meta-build under `project/` (Scala 2.12 syntax, which sbt needs), as managed test sources of a module under
   * `-source:future`: each is copied to `out` rewritten, and left alone when `out` already holds that text (no recompile for nothing).
   */
  def projectSources(project: File, names: Seq[String], out: File): Seq[File] = {
    out.mkdirs()
    names.map { name =>
      val target  = new File(out, name)
      val rewrite = rewritten(new String(Files.readAllBytes(new File(project, name).toPath), UTF_8))
      if (!target.exists || new String(Files.readAllBytes(target.toPath), UTF_8) != rewrite) Files.write(target.toPath, rewrite.getBytes(UTF_8))
      target
    }
  }

  /** `text` in the new syntax, as the header says. */
  def rewritten(text: String): String =
    thenAdded(text)
      .replaceAll("(?m)^(import .+)\\._$", "$1.*")
      .replaceAll("(?m)^(  def apply.*)\\(implicit ", "$1(using ")
      .replace("implicit lazy val _rrc = ", "given _rrc: play.core.routing.ReverseRouteContext = ")

  /**
   * `text` with every `if (cond)` (spaced or not) followed by `then`, every `while (cond)` by `do`, and every `for (enumerators)` written without its
   * parentheses (`for a <- b yield c`, or `for a <- b do c` where no `yield` follows); each condition's parentheses matched around any literal, comment or nested `if(`.
   */
  def thenAdded(text: String): String = {
    val out = new StringBuilder
    var i   = 0
    while (i < text.length) {
      val keyword = keywordAt(text, i)
      val open    = if (keyword.isEmpty) -1 else parenAfter(text, i + keyword.length)
      if (open >= 0) {
        val close = closing(text, open)
        val inner = thenAdded(text.substring(open + 1, close))
        keyword match {
          case "for" =>
            out ++= text.substring(i, open).stripSuffix(" ") ++= " " ++= inner
            if (!text.substring(close + 1).dropWhile(c => c == ' ' || c == '\n').startsWith("yield")) out ++= " do"
          case _ =>
            out ++= text.substring(i, open + 1) ++= inner ++= ")"
            val introducer = if (keyword == "if") " then" else " do"
            if (!text.startsWith(introducer, close + 1) && !guardsCase(text, close + 1)) out ++= introducer
        }
        i = close + 1
      } else {
        val end = literalEnd(text, i)
        out ++= text.substring(i, end)
        i = end
      }
    }
    out.toString
  }

  /** Whether the text from `at` goes on with `=>`: the parenthesised condition just closed is a `case` guard, which takes no `then`. */
  private def guardsCase(text: String, at: Int): Boolean = text.substring(at).dropWhile(_ == ' ').startsWith("=>")

  /** The control keyword (`if`, `while`, `for`) starting a word at `at`, or "" where none does. */
  private def keywordAt(text: String, at: Int): String = {
    val word = at == 0 || !(text.charAt(at - 1).isLetterOrDigit || text.charAt(at - 1) == '_')
    if (!word) "" else Seq("if", "while", "for").find(k => text.startsWith(k, at)).getOrElse("")
  }

  /** The index of the `(` that follows `from` after spaces, or -1 where something else does. */
  private def parenAfter(text: String, from: Int): Int = {
    var j = from
    while (j < text.length && text.charAt(j) == ' ') j += 1
    if (j < text.length && text.charAt(j) == '(') j else -1
  }

  /** The index just past the string, character literal or comment that starts at `at`; `at + 1` where it starts none (one plain character). */
  private def literalEnd(text: String, at: Int): Int =
    if (text.startsWith("\"\"\"", at)) tripleEnd(text, at)
    else if (text.startsWith("/*", at)) endOf(text, "*/", at + 2)
    else if (text.startsWith("//", at)) endOf(text, "\n", at + 2)
    else if (text.charAt(at) == '"') quoteEnd(text, at, '"')
    else if (text.charAt(at) == '\'' && quoteEnd(text, at, '\'') - at <= 4) quoteEnd(text, at, '\'')
    else at + 1

  /** The index just past the triple-quoted string at `at`: it ends at the last quote of the closing run (`""""` closes after content `"`). */
  private def tripleEnd(text: String, at: Int): Int = {
    val closer = text.indexOf("\"\"\"", at + 3)
    if (closer < 0) text.length
    else {
      var end = closer + 3
      while (end < text.length && text.charAt(end) == '"') end += 1
      end
    }
  }

  /** The index past `closer`, searched from `from`; the text's end where it never closes. */
  private def endOf(text: String, closer: String, from: Int): Int = {
    val found = text.indexOf(closer, from)
    if (found < 0) text.length else found + closer.length
  }

  /** The index just past a one-line literal that opens with `quote` at `from`, escapes skipped; `from + 1` where it never closes on its line. */
  private def quoteEnd(text: String, from: Int, quote: Char): Int = {
    var j = from + 1
    while (j < text.length && text.charAt(j) != quote && text.charAt(j) != '\n') j += (if (text.charAt(j) == '\\') 2 else 1)
    if (j < text.length && text.charAt(j) == quote) j + 1 else from + 1
  }

  /** The index of the `)` closing the `(` at `open`, literals and comments skipped. */
  private def closing(text: String, open: Int): Int = {
    var depth = 0
    var j     = open
    var found = -1
    while (found < 0 && j < text.length) {
      val c   = text.charAt(j)
      val end = literalEnd(text, j)
      if (end > j + 1) j = end
      else {
        if (c == '(') depth += 1
        else if (c == ')') { depth -= 1; if (depth == 0) found = j }
        j += 1
      }
    }
    if (found < 0) throw new IllegalArgumentException("unbalanced condition at " + open) else found
  }
}
