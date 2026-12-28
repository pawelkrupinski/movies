package clients.zyte

import scala.jdk.CollectionConverters.*

import tools.HttpFetch

/** An [[HttpFetch]] standing in for the Zyte API: keeps every POST it is sent (url, body, content type, headers) and
 *  answers with `answer`, or refuses with an I/O failure when there is none, so a spec can count the calls and inspect how
 *  they were built. */
open class RecordingZyteApi(answer: Option[String] = None) extends HttpFetch {
  /** One POST as the Zyte client sent it. */
  final case class Post(url: String, body: String, contentType: String, headers: Map[String, String])

  private val sent = new java.util.concurrent.ConcurrentLinkedQueue[Post]
  val sends = new java.util.concurrent.atomic.AtomicInteger(0)

  def posts: Seq[Post] = sent.asScala.toVector

  override def get(url: String): String = throw new UnsupportedOperationException(s"the Zyte API is only POSTed to (url=$url)")

  override def post(url: String, body: String, contentType: String): String = post(url, body, contentType, Map.empty)

  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String = {
    sent.add(Post(url, body, contentType, headers))
    sends.incrementAndGet()
    answer.getOrElse(throw new java.io.IOException("refused by the spec's Zyte API"))
  }
}
