package ratchets.bytecode

import scala.collection.mutable

/** THE STRONGLY CONNECTED COMPONENTS of a directed graph (Tarjan's algorithm), the ones of two or more nodes: the
  * recursive `strongconnect` with its on-stack and lowlink updates. A search is used once: it holds the numbering so far.
  */
private[bytecode] final class StrongComponents(nodes: Seq[String], edges: Set[(String, String)]) {
  private val next = edges.toSeq.groupBy(_._1).map { case (k, v) => k -> v.map(_._2).sorted }
  private var index = 0
  private val indexOf = mutable.Map.empty[String, Int]
  private val low = mutable.Map.empty[String, Int]
  private val stack = mutable.ArrayBuffer.empty[String]
  private val onStack = mutable.Set.empty[String]
  private val out = Seq.newBuilder[Seq[String]]

  /** Each component sorted, the components sorted. */
  def components: Seq[Seq[String]] = {
    (nodes ++ edges.toSeq.flatMap { case (a, b) => Seq(a, b) }).distinct.sorted.foreach(v =>
      if (!indexOf.contains(v)) visit(v))
    out.result().sortBy(_.mkString(" "))
  }

  private def visit(v: String): Unit = {
    indexOf(v) = index; low(v) = index; index += 1
    stack += v; onStack += v
    next.getOrElse(v, Nil).foreach(follow(v, _))
    if (low(v) == indexOf(v)) close(v)
  }

  /** The edge `v` -> `w`: a node not seen is searched first, and `v`'s lowlink falls to what `w` reaches. */
  private def follow(v: String, w: String): Unit =
    if (!indexOf.contains(w)) { visit(w); low(v) = math.min(low(v), low(w)) }
    else if (onStack(w)) low(v) = math.min(low(v), indexOf(w))

  /** `v` is a component's first node: the nodes above it on the stack are its members. */
  private def close(v: String): Unit = {
    val members = Seq.newBuilder[String]
    var w = ""
    while (w != v) { w = stack.remove(stack.size - 1); onStack -= w; members += w }
    val all = members.result()
    if (all.size > 1) out += all.sorted
  }
}
