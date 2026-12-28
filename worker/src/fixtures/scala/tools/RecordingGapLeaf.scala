package tools

import clients.tools.FailingHttpFetch
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue}
import scala.jdk.CollectionConverters.*

/** The end of a replay chain: a request reaching it is one no recording answered -- a MISS. Every miss is counted and
 *  remembered, and `onMiss` says what it means and answers it: named in a missing list and answered empty (a full
 *  corpus's shadow wants the pipeline's answer with the gap), or named and refused (a hermetic leg, a venue replay).
 *
 *  A tool file of scripts/identity-slice (scripts/identity-slice-tool-files.txt): it is dropped into every ref the
 *  slice decides under, so it reads nothing newer than [[FailingHttpFetch]]'s no-argument constructor and [[HttpFetch]]'s four abstract-or-oldest members. */
open class RecordingGapLeaf(onMiss: RecordingGapLeaf.Miss => String) extends FailingHttpFetch() { // every member is overridden: the fake base only keeps the port's named-fake lineage
  import RecordingGapLeaf.{Miss, Request}

  private val count = new AtomicLong()
  private val seen  = ConcurrentHashMap.newKeySet[Request]()
  private val order = new ConcurrentLinkedQueue[Request]()

  /** How many misses were met, each time it was met. */
  def met: Long = count.get()

  /** Whether `request` was missed. */
  def hasMet(request: Request): Boolean = seen.contains(request)

  /** Every request missed, once each, in the order first met. */
  def missed: Seq[Request] = order.asScala.toSeq

  override def get(url: String): String = miss(Miss(Request("GET", url, None)))
  override def get(url: String, headers: Map[String, String]): String = miss(Miss(Request("GET", url, None), headers))
  override def getBytes(url: String): Array[Byte] = miss(Miss(Request("BYTES", url, None))).getBytes(UTF_8)
  override def post(url: String, body: String, contentType: String): String =
    miss(Miss(Request("POST", url, Some(body)), contentType = contentType))

  private def miss(miss: Miss): String = {
    count.incrementAndGet()
    if seen.add(miss.request) then order.add(miss.request)
    onMiss(miss)
  }
}

object RecordingGapLeaf {
  /** What a miss is known by: its method (`GET`, `BYTES` or `POST`), URL and POST body. */
  final case class Request(method: String, url: String, body: Option[String])

  /** A miss as it was asked: the request, and the headers and content type it was sent with. */
  final case class Miss(request: Request, headers: Map[String, String] = Map.empty, contentType: String = "")
}
