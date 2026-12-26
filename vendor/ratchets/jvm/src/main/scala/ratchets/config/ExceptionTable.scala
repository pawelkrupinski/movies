package ratchets.config

/** THE ONE EXCEPTION MODEL's rows, read in Scala (python/ratchets/exemptions.py is the model's reader and the engine
  * that lints it): every table of rows admitting something past a rule on purpose is
  *
  * {{{
  * <kind><TAB><key><TAB><added YYYY-MM-DD><TAB><role>: <specific why>[<TAB><limit>]
  * }}}
  *
  * `#` and blank lines are comments. A LIMITED table has the fifth column, its limit; a presence table (the data tables)
  * has four. This object reads the SHAPE -- the columns, the date, a key and a why -- and leaves what a kind or a limit
  * means to the table's own reader; the specific-why lint and the trailer rules are the Python engine's.
  */
object ExceptionTable {

  /** The columns a table's rows have: a limited table's rows end in their limit, a presence table's in their why. */
  enum Layout derives CanEqual {
    case Limited, Presence
  }

  /** One row: its kind, the key it admits, the day it was added, why, its limit (None in a presence table) and the
    * 1-based line it is on (for the reader's own messages).
    */
  final case class Row(kind: String, key: String, added: String, why: String, limit: Option[String], line: Int) derives CanEqual

  /** Whether `text` is a date, YYYY-MM-DD. */
  def isDate(text: String): Boolean = text.matches("""\d{4}-\d{2}-\d{2}""")

  /** The rows of `lines` that hold their shape, and a sentence (`<file> line N: ...`) for each line that does not. */
  def read(file: String, lines: Seq[String], layout: Layout): (Seq[Row], Seq[String]) = {
    val read: Seq[Either[String, Row]] = lines.zipWithIndex.collect {
      case (line, index) if !isComment(line) => checked(file, index + 1, line, layout)
    }
    (read.collect { case Right(row) => row }, read.collect { case Left(problem) => problem })
  }

  private def isComment(line: String): Boolean = line.trim.isEmpty || line.startsWith("#")

  private def checked(file: String, number: Int, line: String, layout: Layout): Either[String, Row] = {
    val limited = layout == Layout.Limited
    val cols = line.split("\t", -1)
    shapeProblem(cols, limited) match {
      case Some(why) => Left(s"$file line $number: $why")
      case None      => Right(Row(cols(0), cols(1), cols(2), cols(3), if (limited) Some(cols(4)) else None, number))
    }
  }

  /** What is wrong with one row's columns, if anything. */
  private def shapeProblem(cols: Array[String], limited: Boolean): Option[String] = {
    val columns = if (limited) 5 else 4
    val shape = if (limited) "kind<TAB>key<TAB>added<TAB>why<TAB>limit" else "kind<TAB>key<TAB>added<TAB>why"
    if (cols.length != columns) Some(s"not `$shape`")
    else if (!isDate(cols(2))) Some(s"`${cols(2)}` is no date (YYYY-MM-DD)")
    else if (cols(0).isEmpty || cols(1).isEmpty) Some("no kind or no key")
    else if (cols(3).trim.isEmpty) Some(s"${cols(1)} has no why")
    else None
  }

  /** The rows of `lines`; the first line that breaks the shape is an IllegalArgumentException naming it. */
  def parse(file: String, lines: Seq[String], layout: Layout): Seq[Row] = {
    val (rows, problems) = read(file, lines, layout)
    problems.headOption.foreach(problem => throw new IllegalArgumentException(problem))
    rows
  }
}
