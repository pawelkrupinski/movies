package tools

/**
 * An [[HttpFetch]] decorator that remembers what a detail page's GET answered — its body, or a PERMANENT failure — and
 * answers a repeat from memory: the one rule every detail cache keeps, in-process ([[CachingDetailFetch]]) or shared
 * across the fleet (`services.MongoCachingDetailFetch`), which differ only in where they keep it.
 *
 * A 404/410 says something permanent about the URL, so re-asking every pass buys nothing: it is the same answer, and
 * the film whose detail this is stays gated on a fetch that will not start succeeding. A remembered one is thrown
 * again, so callers see the same `HttpStatusException` either way. Every OTHER failure — timeouts, 5xx, rate limits —
 * says something about right now, and stays unremembered so the next pass retries it. The {404, 410} line lives in
 * `HttpStatusException.isDurable` — one definition, several callers.
 *
 * Detail fetches don't vary by request header, so the URL alone is the key. Raw bytes and posts pass straight through
 * (unremembered): a detail cache holds UTF-8 bodies, and re-encoding one would mojibake a legacy single-byte page.
 */
abstract class RememberingDetailFetch(underlying: HttpFetch) extends ForwardingHttpFetch {

  /** What is remembered of `url`: `Right(reply)`, `Left(status)` of a permanent failure, or None for nothing. */
  protected def remembered(url: String): Option[Either[Int, HttpReply]]

  /** Keep what `url` answered: `Right(reply)` (body, content type and the legs that answered), or `Left(status)` of a
   *  permanent failure. */
  protected def remember(url: String, outcome: Either[Int, HttpReply]): Unit

  override final def get(url: String): String = reply(url).body

  /** One read of `url`: the remembered answer, or the underlying fetch's reply with the permanent part of its outcome kept. */
  private def reply(url: String): HttpReply =
    remembered(url).fold(fetchAndRemember(url))(RememberingDetailFetch.replay(url, _))

  private def fetchAndRemember(url: String): HttpReply = {
    val outcome = attempt(url)
    RememberingDetailFetch.toRemember(outcome).foreach(remember(url, _))
    outcome.fold(throw _, identity)
  }

  private def attempt(url: String): Either[HttpStatusException, HttpReply] =
    try Right(underlying.getReply(url, Map.empty))
    catch { case failure: HttpStatusException => Left(failure) }

  override final def get(url: String, headers: Map[String, String]): String = get(url)

  /** A reply is the remembered one, with the content type and the legs that answered it: a read of a detail page must not
   *  skip the memory, and its unexpected-content note must reach the leg that answered. */
  override final def getReply(url: String, headers: Map[String, String]): HttpReply = reply(url)

  protected final def next(url: String): HttpFetch = underlying
  protected final def around[T](url: String)(call: HttpFetch => T): T = call(underlying)
}

object RememberingDetailFetch {
  /** What a remembered answer says when asked again: its reply, or the same `HttpStatusException` it was first. */
  def replay(url: String, answer: Either[Int, HttpReply]): HttpReply =
    answer.fold(code => throw new HttpStatusException(code, "GET", url, None), identity)

  /** What of a read's outcome is kept: a reply, and a permanent failure's status; any other failure says something
   *  about right now and is not. */
  def toRemember(outcome: Either[HttpStatusException, HttpReply]): Option[Either[Int, HttpReply]] = outcome match {
    case Right(reply)                                                 => Some(Right(reply))
    case Left(failure) if HttpStatusException.isDurable(failure.code) => Some(Left(failure.code))
    case Left(_)                                                      => None
  }
}
