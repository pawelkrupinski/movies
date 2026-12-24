package ratchets.quality

/** The tab-separated lines the effect measures read and write: a measure's file whose second-or-later column is a source line
  * number, and the explain file's rows at a source line.
  */
private[quality] object TabLines {

  /** The fields of every non-empty line of `lines`, split into at most `limit` fields (`-1`: all), whose column `lineColumn` is a
    * number (a header or a damaged line is left out).
    */
  def numbered(lines: Seq[String], limit: Int, lineColumn: Int): Seq[Array[String]] =
    lines.filter(_.nonEmpty).map(_.split("\t", limit)).filter { fields =>
      fields.length > lineColumn && fields(lineColumn).nonEmpty && fields(lineColumn).forall(_.isDigit)
    }

  /** An explain row at a source line: `kind<TAB>key<TAB>word<TAB>path:line<TAB>detail...`. */
  def located(kind: String, key: String, word: String, path: String, line: Int, detail: String*): String =
    (Seq(kind, key, word, s"$path:$line") ++ detail).mkString("\t")
}
