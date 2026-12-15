package clients.tools

import tools.{HttpFetch, HttpReply, HttpStatusException}

import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

/** The WIRE of a round-trip spec: a leaf `HttpFetch` that answers every member of the contract -- GET, header GET, raw
 *  bytes, a reply with its content type and final URL, POST with or without headers -- from one script keyed by URL,
 *  and notes each request that reached it as `<member> <url>`. A url scripted [[ScriptedWireHttpFetch.Replied]] answers
 *  that reply to whichever member asks (a String member takes its body, `getBytes` its UTF-8 bytes); one scripted
 *  [[ScriptedWireHttpFetch.Refused]] throws the [[HttpStatusException]] `RealHttpFetch` throws for that status; an
 *  unscripted url fails the spec, so a request that was never meant to reach the wire shows. */
class ScriptedWireHttpFetch(script: Map[String, ScriptedWireHttpFetch.Answer]) extends HttpFetch {
  private val asked = new ConcurrentLinkedQueue[String]

  /** Every request that reached the wire, in order, as `<member> <url>`. */
  def requests: List[String] = asked.asScala.toList

  override def get(url: String): String                                = answer("get", url, "GET").body
  override def get(url: String, headers: Map[String, String]): String  = answer("get+headers", url, "GET").body
  override def getBytes(url: String): Array[Byte]                      = answer("getBytes", url, "GET").body.getBytes(StandardCharsets.UTF_8)
  override def getReply(url: String, headers: Map[String, String]): HttpReply = answer("getReply", url, "GET")

  override def post(url: String, body: String, contentType: String): String = answer("post", url, "POST").body
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    answer("post+headers", url, "POST").body
  override def postReply(url: String, body: String, contentType: String): HttpReply = answer("postReply", url, "POST")

  private def answer(member: String, url: String, method: String): HttpReply = {
    asked.add(s"$member $url")
    script.get(url) match {
      case Some(ScriptedWireHttpFetch.Replied(reply)) => reply
      case Some(ScriptedWireHttpFetch.Refused(code))  => throw new HttpStatusException(code, method, url, retryAfter = None)
      case None                                       => throw new IllegalStateException(s"unscripted wire request: $member $url")
    }
  }
}

object ScriptedWireHttpFetch {
  /** What the wire says to one url. */
  sealed trait Answer
  final case class Replied(reply: HttpReply) extends Answer
  final case class Refused(code: Int)        extends Answer
}
