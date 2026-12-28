package clients.tools

import tools.HttpFetch

/** An `HttpFetch` for a client that only POSTs, and names its tenant or token in the request's headers: each POST is
 *  answered by `respond(url, body, headers)` -- a body, or a throw modelling the upstream failing -- with the headers the
 *  call carried (empty for a header-less `post`); a GET is a bug in the subject and throws.
 *  [[ScriptedByMethodHttpFetch]]'s twin for an API that is read through its headers (Indy's GraphQL). */
open class PostedWithHeadersHttpFetch(respond: (String, String, Map[String, String]) => String) extends HttpFetch {
  override def get(url: String): String = throw new UnsupportedOperationException(s"${getClass.getSimpleName} is read by POST ($url)")
  override def post(url: String, body: String, contentType: String): String = respond(url, body, Map.empty)
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String = respond(url, body, headers)
}
