package ratchets.quality

import ratchets.config.SourceText

import scala.collection.mutable

/** The text of a test source as the test-clone measure counts it (2026-12-12; Paweł: "adjust
  * criteria so the things that would make the tests less readable are not counted"). A test states its own expectations
  * inline and keeps its argument names, so a repeat of those is no duplication to fold. Before CPD reads a source, each
  * expectation below becomes one token of its own and each label is blank, every line break kept (so every copy's lines
  * stay the source's):
  *
  *   - AN ASSERTION STATEMENT, whole, its multi-line expected value with it: a statement of a block holding, outside
  *     its own brackets, an infix ScalaTest matcher (`should`, `shouldBe`, `shouldEqual`, `shouldNot`, `must`,
  *     `mustBe`, `mustEqual`, `mustNot`; `should be`, `should contain`, ... follow the word). `should` or `must` after
  *     a string literal, `it` or `they` is the spec's structure (`"a case" should {`, `it should "..." in`), one before
  *     a `.` is a name (`with should.Matchers`), and the statement still counts; so does a word that only contains
  *     `should` (`shouldRetry`, `.shouldSend(...)`). An argument of a call's `(...)` holding a matcher is taken out the
  *     same way (`withClue(c)(x shouldBe y)`, `xs.foreach(x => x shouldBe 1)`).
  *   - A scalamock VERIFICATION statement, whole: one calling `.verify(...)`, and an `.expects(...)` that ends in
  *     `.never()` (it states no stub, only that the call never comes).
  *   - AN ASSERTION CALL: `assert(...)`, `assertResult(...)` and `fail(...)` wherever they stand (a `case other =>` arm
  *     or `.getOrElse(...)` around one still counts).
  *   - A CALL COUNT of a scalamock expectation: `.once()`, `.twice()`, `.never()`, `.repeated(n)` (and its `.times()`);
  *     the expectation it ends still counts, as it is the stub the test sets up.
  *   - THE EXPECTATION PART of an exception check: `intercept[T]`, `assertThrows[T]`, `the[T] thrownBy` (also
  *     `a[T]`/`an[T]`, as in `val e = the[T] thrownBy f()`), and a matcher statement up to `thrownBy` and from the
  *     matcher after its action (`the[T] thrownBy f() should have message m`). The action inside (the block, or what
  *     follows `thrownBy`) still counts: it is the step the test takes, and a repeated action is the same duplication
  *     as any repeated step. An action written inside an assertion statement (`f(x) shouldBe y`,
  *     `intercept[T](f()).getMessage shouldBe m`) goes with the statement.
  *   - A NAMED ARGUMENT'S LABEL: `name =` at the start of an argument of a call's `(...)`, so `f(amount = a)` counts as
  *     `f(a)`. A `val x = ...` definition is no argument and still counts.
  *
  * Strings and comments are read as such: a matcher word inside either is no code. What is read is the text, not a
  * syntax tree: a statement ends at a line break unless its line ends in an operator or a matcher word, or the next
  * line starts with `.`, an operator or one of those words.
  */
object TestCloneText {

  /** `text` with every expectation replaced by a token of its own and every named-argument label blank, every other
    * character as it was and every line break kept. The token, unique to its place and source, keeps an expectation
    * from joining the code either side of it into one run that neither side is alone: two tests' setups separated by
    * their own assertions are two runs, as they were before the assertions were taken out, and a copy never spans an
    * assertion's lines.
    */
  def counted(text: String): String = {
    val code = Code(text)
    val expectation = new Array[Boolean](text.length)
    val label = new Array[Boolean](text.length)
    def mark(in: Array[Boolean])(range: (Int, Int)): Unit = (range._1 until range._2).foreach(in(_) = true)
    (code.statements ++ code.arguments).flatMap(expectationOf(code, _)).foreach(mark(expectation))
    (assertionCalls(code) ++ exceptionMatchers(code) ++ callCounts(code)).foreach(mark(expectation))
    code.argumentLabels.foreach(mark(label))
    val prefix = s"expectation${Integer.toUnsignedString(text.hashCode, 36)}x"
    val out = new StringBuilder(text.length)
    text.indices.foreach { i =>
      val c = text(i)
      if (expectation(i) && (i == 0 || !expectation(i - 1))) out.append(s" $prefix$i ")
      if (c == '\n' || !(expectation(i) || label(i))) out.append(c)
      else if (label(i)) out.append(' ')
    }
    out.result()
  }

  private val MatcherWords =
    Set("should", "shouldBe", "shouldEqual", "shouldNot", "must", "mustBe", "mustEqual", "mustNot")

  /** A matcher word after one of these is a spec's structure, never an assertion. */
  private val SpecWords = Set("it", "they")

  /** The matcher words a spec's structure also uses after a string (`"a case" should {`); `shouldBe` never is. */
  private val SpecVerbs = Set("should", "must")
  private val AssertionCalls = Set("assert", "assertResult", "fail")
  private val ExceptionMatchers = Set("the", "a", "an")
  private val ExceptionChecks = Set("intercept", "assertThrows")
  private val CallCounts = Set("once", "twice", "never")

  /** The ranges of `statement` that are an expectation: all of it, or all but the action after `thrownBy`, or none. */
  private def expectationOf(code: Code, statement: Statement): Seq[(Int, Int)] = {
    val words = code.wordsAtDepth(statement)
    val whole = Seq((statement.start, statement.end))
    if (words.exists(isMatcher(code, words, _)))
      words.find(_.text == "thrownBy").fold(whole) { thrownBy =>
        // `the[T] thrownBy action should have message m`: the action stays, the expectation either side of it goes
        val after = words.find(w => w.start > thrownBy.end && isMatcher(code, words, w)).map(w => (w.start, statement.end))
        Seq((statement.start, thrownBy.end)) ++ after
      }
    else if (verifiesCalls(code, words) || neverCalled(code, statement, words)) whole
    else Nil
  }

  private def isMatcher(code: Code, words: Seq[Word], w: Word): Boolean =
    MatcherWords(w.text) && code.before(w.start) != '.' && !(code.before(w.start) == '"' && SpecVerbs(w.text)) &&
      !code.nextCodeChar(w.end).exists(i => code.text(i) == '.') && !precededBySpecWord(words, w)

  private def verifiesCalls(code: Code, words: Seq[Word]): Boolean =
    words.exists(w => w.text == "verify" && code.before(w.start) == '.')

  private def neverCalled(code: Code, statement: Statement, words: Seq[Word]): Boolean =
    words.exists(_.text == "expects") && code.text.substring(statement.start, statement.end).trim.endsWith(".never()")

  private def precededBySpecWord(words: Seq[Word], word: Word): Boolean =
    words.takeWhile(_.start < word.start).lastOption.exists(w => SpecWords(w.text))

  /** `assert(...)`, `assertResult(...)`, `fail(...)`, `intercept[T]` and `assertThrows[T]`: the word to its close. */
  private def assertionCalls(code: Code): Seq[(Int, Int)] =
    code.words.flatMap { w =>
      val free = code.before(w.start) != '.'
      val bracket = if (AssertionCalls(w.text)) Some('(') else if (ExceptionChecks(w.text)) Some('[') else None
      val open = code.nextCodeChar(w.end).filter(i => bracket.contains(code.text(i)))
      if (free) open.flatMap(code.closeOf).map(close => (w.start, close + 1)) else None
    }

  /** `the[T] thrownBy`, `an[T] thrownBy`: the matcher to `thrownBy`, the action after it left. */
  private def exceptionMatchers(code: Code): Seq[(Int, Int)] =
    code.words.filter(_.text == "thrownBy").flatMap { thrownBy =>
      code
        .previousCodeChar(thrownBy.start)
        .filter(i => code.text(i) == ']')
        .flatMap(code.openOf)
        .flatMap(open => code.words.find(w => w.end == open && ExceptionMatchers(w.text)))
        .map(matcher => (matcher.start, thrownBy.end))
    }

  /** `.once()`, `.twice()`, `.never()`, `.repeated(n)` and its `.times()`: the dot to the close. */
  private def callCounts(code: Code): Seq[(Int, Int)] =
    code.words.flatMap { w =>
      val dot = code.previousCodeChar(w.start).filter(i => code.text(i) == '.')
      val open = code.nextCodeChar(w.end).filter(i => code.text(i) == '(')
      val close = open.flatMap(code.closeOf)
      val empty = open.zip(close).exists((o, c) => code.nextCodeChar(o + 1).contains(c))
      val counted = w.text == "repeated" || ((CallCounts(w.text) || w.text == "times") && empty)
      if (counted) dot.zip(close).map((d, c) => (d, c + 1)) else None
    }

  /** A statement of a `{...}` block or of the file, `[start, end)`, at bracket depth `depth`. */
  final case class Statement(start: Int, end: Int, depth: Int)

  /** An identifier of the code, `[start, end)`. */
  final case class Word(text: String, start: Int, end: Int)

  /** The source read as code: `masked` is the text with string contents and comments made blank (delimiting quotes
    * kept), so brackets, words and line ends are only the code's.
    */
  final class Code private (val text: String, masked: Array[Char]) {

    /** Each character's bracket depth (an opening bracket at its outer depth). */
    private val depths = new Array[Int](text.length)

    /** Each bracket's matching bracket. */
    private val closes = mutable.Map.empty[Int, Int]

    val statements: Seq[Statement] = new Scan(masked, depths, closes, continues).statements()

    lazy val words: IndexedSeq[Word] = {
      val found = IndexedSeq.newBuilder[Word]
      var i = 0
      while (i < masked.length)
        if (Code.isWordStart(masked(i)) && (i == 0 || !Code.isWordChar(masked(i - 1)))) {
          var end = i + 1
          while (end < masked.length && Code.isWordChar(masked(end))) end += 1
          found += Word(text.substring(i, end), i, end)
          i = end
        } else i += 1
      found.result()
    }

    /** The words of `statement` outside the brackets it opens. */
    def wordsAtDepth(statement: Statement): Seq[Word] = {
      val first = words.search(Word("", statement.start, statement.start))(using Ordering.by(_.start)).insertionPoint
      words.view
        .drop(first)
        .takeWhile(_.end <= statement.end)
        .filter(w => depths(w.start) == statement.depth)
        .toSeq
    }

    /** The code character before `index`, spaces skipped; a line break when there is none. */
    def before(index: Int): Char = previousCodeChar(index).map(masked(_)).getOrElse('\n')

    def previousCodeChar(index: Int): Option[Int] =
      (index - 1 to 0 by -1).find(i => !masked(i).isWhitespace)

    def nextCodeChar(index: Int): Option[Int] =
      (index until masked.length).find(i => !masked(i).isWhitespace)

    /** The bracket closing the one at `open`. */
    def closeOf(open: Int): Option[Int] = closes.get(open)

    /** The bracket opening the one at `close`. */
    def openOf(close: Int): Option[Int] = opensByClose.get(close)

    private lazy val opensByClose: Map[Int, Int] = closes.map(_.swap).toMap

    /** Each argument of a call's `(...)`, at the depth inside it: an assertion can be one (`withClue(c)(x shouldBe y)`,
      * `xs.foreach(x => x shouldBe 1)`).
      */
    lazy val arguments: Seq[Statement] =
      closes.toSeq.filter((open, _) => masked(open) == '(').sortBy(_._1).flatMap { (open, close) =>
        val commas = (open + 1 until close).filter(i => masked(i) == ',' && depths(i) == depths(open) + 1)
        (open +: commas).zip(commas :+ close).map((from, to) => Statement(from + 1, to, depths(open) + 1))
      }

    /** Each named argument's label, `name` to its `=`. */
    lazy val argumentLabels: Seq[(Int, Int)] = arguments.flatMap(argument => label(argument.start - 1))

    private def label(separator: Int): Option[(Int, Int)] =
      nextCodeChar(separator + 1).filter(i => Code.isWordStart(masked(i))).flatMap { start =>
        // the word ends at the argument's own `)` or `,` at the latest, so a non-word character always follows it
        val end = masked.indexWhere(c => !Code.isWordChar(c), start)
        nextCodeChar(end)
          .filter { equals =>
            masked(equals) == '=' && equals + 1 < masked.length && masked(equals + 1) != '=' && masked(
              equals + 1) != '>'
          }
          .map(equals => (start, equals + 1))
      }

    /** Whether the statement open at the line break `newline` goes on to the next line. */
    private def continues(newline: Int): Boolean = {
      val last = previousCodeChar(newline)
      val next = nextCodeChar(newline)
      last.exists(i => Code.Operators(masked(i)) || Code.ContinuingWords(wordEndingAt(i))) ||
      next.exists(i => masked(i) == '.' || Code.Operators(masked(i)) || Code.ContinuingWords(wordStartingAt(i)))
    }

    private def wordEndingAt(i: Int): String =
      if (!Code.isWordChar(masked(i))) ""
      else text.substring((i to 0 by -1).takeWhile(j => Code.isWordChar(masked(j))).lastOption.getOrElse(i), i + 1)

    private def wordStartingAt(i: Int): String =
      text.substring(i, (i until masked.length).find(j => !Code.isWordChar(masked(j))).getOrElse(masked.length))
  }

  /** One pass over the masked text: each statement of a `{...}` block or of the file, ended at a `;`, a closing brace
    * or a line break the statement does not continue past (`continues`), and each character's bracket depth and
    * bracket's match recorded into `depths` and `closes`.
    */
  final private class Scan(
      masked: Array[Char],
      depths: Array[Int],
      closes: mutable.Map[Int, Int],
      continues: Int => Boolean) {
    private val Opening = Set('{', '(', '[')
    private val Closing = Set('}', ')', ']')
    private val found = Seq.newBuilder[Statement]
    private val opens = mutable.Stack.empty[Int] // the open brackets' positions
    private val starts = mutable.Stack[Int](-1) // a block's (or the file's) open statement, -1 for none

    def statements(): Seq[Statement] = {
      masked.indices.foreach(step)
      close(masked.length)
      found.result()
    }

    private def inBlock = opens.isEmpty || masked(opens.top) == '{'

    private def close(end: Int): Unit =
      if (starts.top >= 0) {
        found += Statement(starts.top, end, opens.size)
        starts(0) = -1
      }

    private def step(i: Int): Unit = {
      val c = masked(i)
      depths(i) = opens.size
      if (startsStatement(c)) starts(0) = i
      if (Opening(c)) open(i, c)
      else if (Closing(c) && opens.nonEmpty) closeBracket(i, c)
      else if (endsStatement(i, c)) close(i)
    }

    private def endsStatement(i: Int, c: Char): Boolean =
      inBlock && (c == ';' || (c == '\n' && starts.top >= 0 && !continues(i)))

    private def startsStatement(c: Char): Boolean =
      inBlock && starts.top < 0 && !c.isWhitespace && c != '}' && c != ';'

    private def open(i: Int, c: Char): Unit = {
      opens.push(i)
      if (c == '{') starts.push(-1)
    }

    private def closeBracket(i: Int, c: Char): Unit = {
      if (c == '}') {
        close(i)
        val _ = starts.pop()
      }
      closes(opens.pop()) = i
    }
  }

  object Code {

    /** A line ending in one of these goes on, and so does a line after one starting with it. */
    val Operators: Set[Char] = "=+-*/&|<>:!%^~".toSet

    val ContinuingWords: Set[String] =
      MatcherWords ++ Set("with", "extends", "else", "yield", "then", "do", "catch", "finally", "match", "thrownBy")

    def isWordStart(c: Char): Boolean = c.isLetter || c == '_'
    def isWordChar(c: Char): Boolean = c.isLetterOrDigit || c == '_'

    def apply(text: String): Code = new Code(text, mask(text))

    /** `text` with comments and string contents blank (quotes kept), its line breaks kept but a string's. */
    private def mask(text: String): Array[Char] = {
      val masked = text.toCharArray
      var i = 0
      while (i < text.length) {
        val end = literalEnd(text, i)
        if (end > i) {
          blank(masked, i, end, quote = text(i) == '"' || (text(i) == '\'' && end - i > 1))
          i = end
        } else i += 1
      }
      masked
    }

    // a comment's line breaks are kept; a multi-line string's are not, as no statement ends inside one
    private def blank(masked: Array[Char], start: Int, end: Int, quote: Boolean): Unit =
      (start until end).foreach { i =>
        val delimiter = quote && (i == start || i == end - 1)
        if (!delimiter && (quote || masked(i) != '\n')) masked(i) = ' '
      }

    /** The end of the comment, string or character literal starting at `i`, or `i` when none starts there. */
    private def literalEnd(text: String, i: Int): Int =
      if (text.startsWith("//", i)) lineEnd(text, i)
      else if (text.startsWith("/*", i)) SourceText.blockCommentEnd(text, i)
      else if (text.startsWith("\"\"\"", i)) tripleQuotedEnd(text, i)
      else if (text(i) == '"') stringEnd(text, i + 1, interpolated = i > 0 && isWordChar(text(i - 1)))
      else if (text(i) == '\'') characterEnd(text, i)
      else i

    private def lineEnd(text: String, i: Int): Int = { val nl = text.indexOf('\n', i); if (nl < 0) text.length else nl }

    /** A triple-quoted string's end, past any quotes right after its closing three. */
    private def tripleQuotedEnd(text: String, i: Int): Int = {
      val close = text.indexOf("\"\"\"", i + 3)
      if (close < 0) text.length
      else (close + 3 until text.length).find(j => text(j) != '"').getOrElse(text.length)
    }

    /** A character literal's end, `'x'` or an escaped one to its closing quote; `i` when the quote starts none. */
    private def characterEnd(text: String, i: Int): Int =
      if (i + 2 < text.length && text(i + 1) == '\\') text.indexOf('\'', i + 2) + 1 max (i + 1)
      else if (i + 2 < text.length && text(i + 2) == '\'') i + 3
      else i

    /** The end of a one-line string whose content starts at `start`; `${...}` code in an interpolated one skipped. */
    private def stringEnd(text: String, start: Int, interpolated: Boolean): Int = {
      var i = start
      while (i < text.length && text(i) != '"' && text(i) != '\n')
        if (text(i) == '\\') i += 2
        else if (interpolated && text.startsWith("${", i)) i = codeEnd(text, i + 2)
        else i += 1
      (i + 1) min text.length
    }

    /** The end of the `${...}` code whose body starts at `start`: past its closing brace. */
    private def codeEnd(text: String, start: Int): Int = {
      var depth = 1
      var i = start
      while (i < text.length && depth > 0) {
        val end = literalEnd(text, i)
        if (end > i) i = end
        else {
          if (text(i) == '{') depth += 1 else if (text(i) == '}') depth -= 1
          i += 1
        }
      }
      i
    }
  }
}
