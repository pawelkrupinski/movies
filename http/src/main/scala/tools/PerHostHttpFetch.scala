package tools

/**
 * A decorator that keys what it does on the host of each request (a breaker's state, a gate, a tally): [[aroundHost]] is
 * handed the host and the call, and a url naming no host (unparseable) goes through to `delegate` untouched, there being
 * nothing to key on. A note about a reply is no request: it goes straight to `delegate`.
 */
abstract class PerHostHttpFetch(protected val delegate: HttpFetch) extends ForwardingHttpFetch {

  /** Makes `call` for a request to `url`, whose host is `host`. */
  protected def aroundHost[T](host: String, url: String)(call: HttpFetch => T): T

  protected final def next(url: String): HttpFetch = delegate
  protected final def around[T](url: String)(call: HttpFetch => T): T =
    UrlHost.of(url).fold(call(delegate))(aroundHost(_, url)(call))
}
