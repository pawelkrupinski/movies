package tools

/** The page a [[StoredOnlyFetch]] was asked for is not in the store it stands under. */
final class PageNotStored(val url: String) extends RuntimeException(s"page not stored: ${RedactedUrl(url)}")

/** The leaf under a detail cache that makes the cache read-only: a hit answers from the store, a miss throws
 *  [[PageNotStored]] — no request leaves the process. It is no [[HttpStatusException]], so the cache keeps nothing of
 *  the miss (a 404 would be stored as the page's permanent answer). */
object StoredOnlyFetch extends HttpFetch {
  def get(url: String): String = throw new PageNotStored(url)
  def post(url: String, body: String, contentType: String): String = throw new PageNotStored(url)
}
