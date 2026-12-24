package ratchets.bytecode

import scala.collection.mutable

/** THE READ OF ONE LAYER TABLE (what [[Coupling.Layers.parse]] returns; the rows are described there): each line a
  * `layer`, `rank`, `allow` or `infrastructure` row, refused with its line number when it is of any other shape or its
  * columns do not hold. A reader is used once: it holds the rows found so far.
  */
private[bytecode] final class LayerTableReader(rootPackage: String) {
  private val layers = Seq.newBuilder[(String, Int)]
  private val allowed = Set.newBuilder[(String, String)]
  private val infrastructure = Set.newBuilder[String]
  private val ranks = mutable.LinkedHashMap.empty[String, Int]

  def read(lines: Seq[String]): Coupling.Layers = {
    lines.zipWithIndex.foreach { case (line, index) => row(line, index + 1) }
    val table = Coupling.Layers(layers.result(), allowed.result(), ranks.toMap, rootPackage, infrastructure.result())
    ranks.keys
      .filter(p => table.layerOf(p).isEmpty)
      .foreach(p => throw new IllegalArgumentException(s"coupling-layers.tsv: $p is ranked but no `layer` row places it"))
    table
  }

  private def bad(n: Int, why: String): Nothing = throw new IllegalArgumentException(s"coupling-layers.tsv line $n: $why")

  private def isNumber(text: String): Boolean = text.nonEmpty && text.forall(_.isDigit)

  private def row(line: String, n: Int): Unit =
    if (!(line.trim.isEmpty || line.startsWith("#"))) {
      val cols: Array[String] = line.split("\t", -1)
      (cols(0), cols.length) match {
        case ("layer", 4)          => layerRow(cols, n)
        case ("rank", 4)           => rankRow(cols, n)
        case ("allow", 3)          => allowRow(cols, n)
        case ("infrastructure", 3) => infrastructureRow(cols, n)
        case _                     => bad(n, "not a `layer`, `rank`, `allow` or `infrastructure` row")
      }
    }

  private def layerRow(cols: Array[String], n: Int): Unit = {
    if (!isNumber(cols(1))) bad(n, s"layer `${cols(1)}` is not a number")
    layers += ((cols(2), cols(1).toInt))
  }

  private def rankRow(cols: Array[String], n: Int): Unit = {
    if (!isNumber(cols(1))) bad(n, s"rank `${cols(1)}` is not a number")
    if (cols(3).trim.isEmpty) bad(n, s"the rank of ${cols(2)} has no why")
    if (ranks.contains(cols(2))) bad(n, s"${cols(2)} is ranked twice")
    ranks(cols(2)) = cols(1).toInt
  }

  private def allowRow(cols: Array[String], n: Int): Unit = {
    if (cols(2).trim.isEmpty) bad(n, s"the allowed edge ${cols(1)} has no why")
    val ends: Array[String] = cols(1).split("->", -1)
    if (ends.length != 2 || ends(0).isEmpty || ends(1).isEmpty) bad(n, s"`${cols(1)}` is not <from>-><to>")
    allowed += ((ends(0), ends(1)))
  }

  private def infrastructureRow(cols: Array[String], n: Int): Unit = {
    if (cols(1).isEmpty) bad(n, "an infrastructure row names no package")
    if (cols(2).trim.isEmpty) bad(n, s"the infrastructure package ${cols(1)} has no why")
    infrastructure += cols(1)
  }
}
