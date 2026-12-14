package tools

import scala.util.Try

/** `underlying`, every text reply it gives — or the failure in its place — handed to `listener` before it is answered
 *  on: what a store that files each answer as it arrives listens with (`TmdbNormalizer`). The request and its answer
 *  are unchanged; a byte read passes untapped, since a listener reads text. */
final class ReplyTap(underlying: HttpFetch, listener: ReplyTap.Listener) extends ForwardingHttpFetch {
  protected def next(url: String): HttpFetch = underlying
  protected def around[T](url: String)(call: HttpFetch => T): T = call(underlying)

  override def get(url: String): String = tapped(listener.replied("GET", url, _))(HttpReply(underlying.get(url))).body
  override def get(url: String, headers: Map[String, String]): String =
    tapped(listener.replied("GET", url, _))(HttpReply(underlying.get(url, headers))).body
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    tapped(listener.replied("GET", url, _))(underlying.getReply(url, headers))
  override def post(url: String, body: String, contentType: String): String =
    tapped(listener.repliedToPost(url, body, _))(HttpReply(underlying.post(url, body, contentType))).body
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    tapped(listener.repliedToPost(url, body, _))(HttpReply(underlying.post(url, body, contentType, headers))).body
  override def postReply(url: String, body: String, contentType: String): HttpReply =
    tapped(listener.repliedToPost(url, body, _))(underlying.postReply(url, body, contentType))

  private def tapped(hear: Try[String] => Unit)(call: => HttpReply): HttpReply = {
    val outcome = Try(call)
    hear(outcome.map(_.body))
    outcome.fold(throw _, identity)
  }
}

object ReplyTap {
  /** Told each reply a [[ReplyTap]] passes on. It must not throw: a listener's trouble is its own, never the request's. */
  trait Listener {
    def replied(method: String, url: String, reply: Try[String]): Unit
    def repliedToPost(url: String, body: String, reply: Try[String]): Unit
  }
}
