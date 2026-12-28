package tools

import scala.compiletime.asMatchable

/**
 * A page's `<script …>…</script>` elements, each as its attribute text and its raw body, read without
 * building the page's DOM: a script's text is raw up to its first `</script` closing (HTML's
 * script-data state), so the few data islands a rating page is read for — its JSON-LD blocks, Rotten
 * Tomatoes' `media-scorecard-json` — need no parser.
 *
 * Exactly what `(?is)<script\b([^>]*)>(.*?)</script\s*>` matches, in its order, but found with
 * `indexOf` rather than that regex's lazy `.*?`, which tried the closing at every character of every
 * script body: rating pages inline hundreds of kilobytes of script, and that scan was the largest
 * single cost of a rating refresh (~11% of a US convergence leg's CPU, JFR). `HtmlScriptsSpec` holds
 * the two to the same answer; `JsonLdScanSpec` holds the readers to Jsoup's on every recorded page.
 */
object HtmlScripts {

  /** One script element: the text between `<script` and its `>`, and its raw body — cut out of the
   *  page only when asked for: a rating page inlines hundreds of kilobytes of script no reader wants. */
  final class Script(val attributes: String, page: String, from: Int, until: Int) {
    def body: String = page.substring(from, until)
    override def equals(other: Any): Boolean = other.asMatchable match {
      case that: Script => attributes == that.attributes && body == that.body
      case _            => false
    }
    override def hashCode: Int = (attributes, body).##
    override def toString: String = s"Script($attributes, $body)"
  }
  object Script {
    def apply(attributes: String, body: String): Script = new Script(attributes, body, 0, body.length)
  }

  private val Open  = "script"
  private val Close = "/script"

  /** Every script element of `html`, in page order. */
  def all(html: String): Iterator[Script] = new Scripts(html)

  /** The scripts of `html` in order, each found as the one before it is taken. */
  private final class Scripts(html: String) extends Iterator[Script] {
    private var from = 0
    private var upcoming: Option[Script] = advance()
    def hasNext: Boolean = upcoming.isDefined
    def next(): Script = upcoming match {
      case Some(script) => upcoming = advance(); script
      case None         => throw new NoSuchElementException("no further script")
    }

    private def advance(): Option[Script] = {
      val found = scriptFrom(html.indexOf('<', from))
      from = found.fold(html.length)(_._2)
      found.map(_._1)
    }

    /** The first script whose opening tag starts at or after `at` (a `<`, or -1 for none), with where its match
     *  ends. No `>` after an opening means none after any later one, and no closing after the body means none
     *  after any later body: nothing further can match. */
    @scala.annotation.tailrec
    private def scriptFrom(at: Int): Option[(Script, Int)] =
      if at < 0 then None
      else if opensScript(at) then scriptOpenedAt(at)
      else scriptFrom(html.indexOf('<', at + 1))

    /** An opening `<script` at `at`, the name a whole word (the regex's `\b`). */
    private def opensScript(at: Int): Boolean = asciiIgnoringCase(html, at + 1, Open) && !wordAt(html, at + 1 + Open.length)

    /** The script whose opening tag starts at `at`, with where its match ends: none when no `>` ends the tag or no
     *  closing follows the body. */
    private def scriptOpenedAt(at: Int): Option[(Script, Int)] = {
      val name = at + 1 + Open.length
      val end  = html.indexOf('>', name)
      if end == -1 then None
      else closing(html, end + 1).map { case (bodyEnd, matchEnd) =>
        (new Script(html.substring(name, end), html, end + 1, bodyEnd), matchEnd)
      }
    }
  }

  /** The first `</script\s*>` at or after `from`: where the body ends, and where the match does. */
  @scala.annotation.tailrec
  private def closing(html: String, from: Int): Option[(Int, Int)] = {
    val at = html.indexOf('<', from)
    if at == -1 then None
    else closingTagEnd(html, at) match {
      case Some(end) => Some((at, end))
      case None      => closing(html, at + 1)
    }
  }

  /** Where a `</script\s*>` starting at `at` ends, when one does. */
  private def closingTagEnd(html: String, at: Int): Option[Int] =
    if !asciiIgnoringCase(html, at + 1, Close) then None
    else {
      var i = at + 1 + Close.length
      while i < html.length && isSpace(html.charAt(i)) do i += 1
      Option.when(i < html.length && html.charAt(i) == '>')(i + 1)
    }

  /** `html` holds `lower` at `at`, ASCII letters compared without case — the regex's `(?i)`, which
   *  folds ASCII only. */
  private def asciiIgnoringCase(html: String, at: Int, lower: String): Boolean = {
    var i = 0
    while i < lower.length && at + i < html.length && { val c = html.charAt(at + i); c == lower.charAt(i) || c == lower.charAt(i).toUpper } do i += 1
    i == lower.length
  }

  /** A word character at `at` — the regex's `\b` after `script` fails on one. */
  private def wordAt(html: String, at: Int): Boolean =
    at < html.length && { val c = html.charAt(at); (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' }

  /** The regex's `\s`: ASCII whitespace. */
  private def isSpace(c: Char): Boolean = c == ' ' || c == '\t' || c == '\n' || c == '\u000B' || c == '\f' || c == '\r'
}
