package ratchets.bytecode

import scala.collection.mutable.ArrayBuffer

/** WHICH SOURCE LINES OF ONE METHOD BODY NO RUN EXECUTES TOGETHER, from its control-flow graph: two lines' calls are
  * EXCLUSIVE when no call on either line reaches a call on the other -- not by a jump, a fall-through, a loop's way back
  * nor a thrown exception's handler. The arms of one `match`, an `if`'s two sides: one run of the method takes one of
  * them. A call after the `match` is reached from every arm, so it is exclusive with none; nor is anything in a loop
  * whose body holds both arms (the next turn takes the other), nor a `try` body and its handler.
  *
  * What a body's graph cannot show stays joined here: two lambdas (an `Either.fold`'s two sides) are two methods, and
  * which of them a library call runs is its own business -- known only for a list of combinators
  * ([[ClassReferences.Alternatives]]).
  */
private[bytecode] object ControlFlow {

  /** One exception table entry: the instructions in `[start, end)` may throw to `handler`. */
  final case class Handler(start: Int, end: Int, handler: Int)

  /** Each line holding a call -> the lines holding a call whose calls are exclusive with it ([[ControlFlow]]); a line
    * exclusive with none is left out. `starts`: every instruction's offset; `calls`: each call's offset and line.
    */
  def exclusiveLines(code: Array[Byte], starts: Seq[Int], handlers: Seq[Handler], calls: Seq[(Int, Int)]): Map[Int, Set[Int]] = {
    val lines: Map[Int, Seq[Int]] = calls.filter(_._2 > 0).groupMap(_._2)(_._1)
    if (lines.size < 2) Map.empty else apart(lines, reachedLines(new Graph(code, starts, handlers), lines))
  }

  /** Each line -> the other lines holding a call some run reaches after one of its own. */
  private def reachedLines(graph: Graph, lines: Map[Int, Seq[Int]]): Map[Int, Set[Int]] =
    lines.map { case (line, offsets) =>
      val reached = graph.reachedFrom(offsets)
      line -> lines.collect { case (other, at) if other != line && at.exists(reached) => other }.toSet
    }

  /** Each line -> the lines neither reaching the other; a line with none left out. */
  private def apart(lines: Map[Int, Seq[Int]], reaches: Map[Int, Set[Int]]): Map[Int, Set[Int]] =
    lines.keys.toSeq.map { line =>
      line -> lines.keySet.filter(other => other != line && !reaches(line)(other) && !reaches(other)(line))
    }.filter(_._2.nonEmpty).toMap

  /** The instructions of one body as a graph: each instruction's successors, by its index in `starts`. */
  final private class Graph(code: Array[Byte], starts: Seq[Int], handlers: Seq[Handler]) {
    private val indexOf: Map[Int, Int] = starts.zipWithIndex.toMap
    private val next: Array[Array[Int]] = starts.toArray.map { pc =>
      val thrown = handlers.collect { case h if h.start <= pc && pc < h.end => h.handler }
      (Instructions.successors(code, pc) ++ thrown).flatMap(indexOf.get).distinct.toArray
    }

    /** The offsets of every instruction some run reaches after one of `from` (one of `from` itself only by a loop). */
    def reachedFrom(from: Seq[Int]): Int => Boolean = {
      val seen = new Array[Boolean](starts.size)
      val frontier = ArrayBuffer.empty[Int]
      from.flatMap(indexOf.get).foreach(i => frontier ++= next(i))
      while (frontier.nonEmpty) {
        val i = frontier.remove(frontier.size - 1)
        if (!seen(i)) { seen(i) = true; frontier ++= next(i) }
      }
      offset => indexOf.get(offset).exists(seen)
    }
  }
}
