package clients.tools

import tools.{ForwardingHttpFetch, HttpFetch, HttpReply}

import java.nio.charset.StandardCharsets.UTF_8

/** A `delegate` (usually a [[FakeHttpFetch]] replay) with some requests answered otherwise: a GET whose URL `patch` is
 *  defined at gets `patch(url)`, and a POST whose `(url, body)` `postPatch` is defined at gets `postPatch(url -> body)` --
 *  a doctored page, or a throw modelling that one request failing. Every other request goes to the delegate unchanged,
 *  its headers, reply and notes included. For "the recorded venue, but this one day is down". */
open class PatchedHttpFetch(delegate: HttpFetch)(patch: PartialFunction[String, String],
                                            postPatch: PartialFunction[(String, String), String] = PartialFunction.empty)
    extends ForwardingHttpFetch {
  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = call(delegate)

  override def get(url: String): String = patched(url)(identity)(delegate.get(url))
  override def get(url: String, headers: Map[String, String]): String = patched(url)(identity)(delegate.get(url, headers))
  override def getBytes(url: String): Array[Byte] = patched(url)(_.getBytes(UTF_8))(delegate.getBytes(url))
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    patched(url)(HttpReply(_))(delegate.getReply(url, headers))
  override def post(url: String, body: String, contentType: String): String =
    patchedPost(url, body)(identity)(delegate.post(url, body, contentType))
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    patchedPost(url, body)(identity)(delegate.post(url, body, contentType, headers))
  override def postReply(url: String, body: String, contentType: String): HttpReply =
    patchedPost(url, body)(HttpReply(_))(delegate.postReply(url, body, contentType))

  private def patched[T](url: String)(as: String => T)(otherwise: => T): T = patch.andThen(as).applyOrElse(url, (_: String) => otherwise)
  private def patchedPost[T](url: String, body: String)(as: String => T)(otherwise: => T): T =
    postPatch.andThen(as).applyOrElse(url -> body, (_: (String, String)) => otherwise)
}
