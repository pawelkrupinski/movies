package clients.tools

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import tools.GetOnlyHttpFetch

/** A GET leaf that writes down the URL and request headers each call ARRIVED with, and answers `name` -- or, when
 *  `down`, throws `"<name> is down"` so the next backend of a chain is tried. For a spec that a delegating wrapper
 *  carries the caller's headers to the leaf (a header-less `get(url)` is the same call with no headers). */
class HeaderRecordingFetch(name: String, down: Boolean = false) extends GetOnlyHttpFetch {
  private val arrived = new ConcurrentLinkedQueue[(String, Map[String, String])]

  /** Every call so far, in order: its URL and the headers it carried. */
  def seen: Seq[(String, Map[String, String])] = arrived.asScala.toSeq

  /** The headers of every call so far, in order. */
  def headersSeen: Seq[Map[String, String]] = seen.map(_._2)

  override def get(url: String): String = get(url, Map.empty)
  override def get(url: String, headers: Map[String, String]): String = {
    arrived.add(url -> headers)
    if down then throw new RuntimeException(s"$name is down") else name
  }
}
