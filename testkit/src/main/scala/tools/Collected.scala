package tools

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

/** What several threads append to and a spec reads back: a spec's recording buffer, with no monitor. Appends keep
 *  their order per thread; a read is a snapshot. */
final class Collected[A] {
  private val items = new ConcurrentLinkedQueue[A]

  def +=(item: A): this.type = { items.add(item); this }
  def toSeq: Seq[A]          = items.asScala.toVector
  def foreach[U](f: A => U): Unit = toSeq.foreach(f)
  def size: Int              = items.size
  def isEmpty: Boolean       = items.isEmpty
  def nonEmpty: Boolean      = !items.isEmpty
  def clear(): Unit          = items.clear()
}
