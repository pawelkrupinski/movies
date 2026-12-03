package kinowo.build

/**
 * THE ONE EXCEPTION TABLE (docs/design/ratchet-unification.md; scripts/design-rules/exemptions.py is its Python reader and
 * the engine that lints it): every table of rows that admit something past a rule on purpose is
 *
 * {{{
 * <kind><TAB><key><TAB><added YYYY-MM-DD><TAB><role>: <specific why>[<TAB><limit>]
 * }}}
 *
 * `#` and blank lines are comments. A LIMITED table (the coupling exemptions) has the fifth column, its limit; a presence
 * table (the quality data tables) has four. This object reads the SHAPE -- the columns, the date, a key and a why -- and
 * leaves what a kind or a limit means to the table's own reader ([[Coupling.Exemptions]], `quality.DataTables`); the
 * specific-why lint and the trailer rules are the Python engine's, run on every push.
 *
 * Compiled into the build (Scala 2.12), common's tests and the quality module (Scala 3): written in the syntax all accept.
 */
object ExceptionTable {

  /** One row: its kind, the key it admits, the day it was added, why, its limit (None in a presence table) and the 1-based
   *  line it is on (for the reader's own messages). */
  final case class Row(kind: String, key: String, added: String, why: String, limit: Option[String], line: Int)

  private val IsoDate = """\d{4}-\d{2}-\d{2}"""

  /** The rows of `lines` that hold their shape, and a sentence (`<file> line N: ...`) for each line that does not. */
  def read(file: String, lines: Seq[String], limited: Boolean): (Seq[Row], Seq[String]) = {
    val columns = if (limited) 5 else 4
    val shape = if (limited) "kind<TAB>key<TAB>added<TAB>why<TAB>limit" else "kind<TAB>key<TAB>added<TAB>why"
    val read: Seq[Either[String, Row]] = lines.zipWithIndex.flatMap { case (line, index) =>
      def bad(why: String): Either[String, Row] = Left(s"$file line ${index + 1}: $why")
      if (line.trim.isEmpty || line.startsWith("#")) None
      else {
        val cols = line.split("\t", -1)
        Some(
          if (cols.length != columns) bad(s"not `$shape`")
          else if (!cols(2).matches(IsoDate)) bad(s"`${cols(2)}` is no date (YYYY-MM-DD)")
          else if (cols(0).isEmpty || cols(1).isEmpty) bad("no kind or no key")
          else if (cols(3).trim.isEmpty) bad(s"${cols(1)} has no why")
          else Right(Row(cols(0), cols(1), cols(2), cols(3), if (limited) Some(cols(4)) else None, index + 1)))
      }
    }
    (read.collect { case Right(row) => row }, read.collect { case Left(problem) => problem })
  }

  /** The rows of `lines`; the first line that breaks the shape is an IllegalArgumentException naming it. */
  def parse(file: String, lines: Seq[String], limited: Boolean): Seq[Row] = {
    val (rows, problems) = read(file, lines, limited)
    problems.headOption.foreach(problem => throw new IllegalArgumentException(problem))
    rows
  }
}
