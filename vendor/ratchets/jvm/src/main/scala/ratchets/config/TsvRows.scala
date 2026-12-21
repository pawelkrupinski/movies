package ratchets.config

/** The rows of a tab-separated rule table: a blank line and a `#` comment are no row, the cells keep their empty ends. */
object TsvRows {

  /** Each row's cells with its 1-based line number in the file. */
  def numbered(lines: Seq[String]): Seq[(Seq[String], Int)] =
    lines.zipWithIndex.filterNot { case (l, _) => l.trim.isEmpty || l.startsWith("#") }.map { case (l, i) =>
      (l.split("\t", -1).toSeq, i + 1)
    }

  /** Each row's cells. */
  def of(lines: Seq[String]): Seq[Seq[String]] = numbered(lines).map(_._1)
}
