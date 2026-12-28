package clients.tools

import tools.GetOnlyHttpFetch

/** A GET-only `HttpFetch` that answers each request with `respond(url, headers)` -- a body, or a throw modelling the upstream
 *  failing -- where `headers` are the ones the call carried (empty for a header-less `get`). [[ScriptedByUrlHttpFetch]]'s
 *  twin for a subject that authenticates in a header (a bearer an API revokes, a tenant it names). */
open class HeadersByUrlHttpFetch(respond: (String, Map[String, String]) => String) extends GetOnlyHttpFetch {
  override def get(url: String): String = respond(url, Map.empty)
  override def get(url: String, headers: Map[String, String]): String = respond(url, headers)
}
