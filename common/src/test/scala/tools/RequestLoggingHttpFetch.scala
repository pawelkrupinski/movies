package tools

import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

/** The delegate a decorator spec wraps (a log of the REQUESTS that reached it; `clients.tools.RecordingHttpFetch` is the
 *  recorder that writes RESPONSES to fixture files): answers each GET through `respond` — swappable, so a
 *  response can flip mid-test — and records every request that reached it, so the spec can
 *  assert what the decorator forwarded and what it answered on its own. Safe across threads.
 *
 *  A byte read is recorded as `bytes:<url>`, apart from a GET of the same URL, so a spec can
 *  tell a forwarded `getBytes` from a decorator that decoded a GET instead. */
final class RequestLoggingHttpFetch(initial: String => String = url => s"body of $url") extends GetOnlyHttpFetch {
  private val answer = new AtomicReference(initial)
  private val log = new ConcurrentLinkedQueue[String]()

  def respond: String => String                  = answer.get()
  def respond_=(next: String => String): Unit = answer.set(next)

  override def get(url: String): String = { log.add(url); respond(url) }

  override def getBytes(url: String): Array[Byte] = { log.add(s"bytes:$url"); respond(url).getBytes(UTF_8) }

  /** Every request that reached this delegate, in arrival order. */
  def requested: List[String] = log.asScala.toList

  /** How many requests reached this delegate. */
  def calls: Int = log.size
}
