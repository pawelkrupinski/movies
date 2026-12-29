package tools

/** A test decorator over `delegate` whose logic sits in its four String members -- `get`, `get` with headers, `getBytes`
 *  and `post`, each of which the subclass overrides to note, replay, gate or answer a request of its own before (or
 *  instead of) asking `delegate`. The members the subclass leaves alone go to `delegate` as [[ForwardingHttpFetch]]
 *  sends them; the two REPLY members are the exception: a reply is the body those String members answer, as
 *  [[HttpFetch]]'s own defaults make it, so a read through `getReply` / `postReply` meets the decorator's logic and is not
 *  forwarded past it (a recording that noted no JSON read, a gap that went unmet). */
abstract class StringMemberDecorator(delegate: HttpFetch) extends ForwardingHttpFetch {
  protected def next(url: String): HttpFetch                       = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = call(delegate)

  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    HttpReply(if headers.isEmpty then get(url) else get(url, headers))

  override def postReply(url: String, body: String, contentType: String): HttpReply = HttpReply(post(url, body, contentType))
}
