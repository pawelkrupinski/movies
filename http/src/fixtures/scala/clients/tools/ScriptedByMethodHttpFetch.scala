package clients.tools

import tools.HttpFetch

/** An `HttpFetch` whose GETs are answered by `onGet(url)` and whose POSTs by `onPost(url, body)` -- each returns a body or
 *  throws to model the upstream failing. For a subject that decides on the POST body (IMDb's GraphQL names the id in it),
 *  where [[ScriptedByUrlHttpFetch]] and [[AnyMethodByUrlHttpFetch]] only read the URL. */
open class ScriptedByMethodHttpFetch(onGet: String => String, onPost: (String, String) => String) extends HttpFetch {
  override def get(url: String): String = onGet(url)
  override def post(url: String, body: String, contentType: String): String = onPost(url, body)
}

object ScriptedByMethodHttpFetch {
  /** A fetch for a client that only POSTs (`ImdbClient`): a GET is a bug in the subject and throws. */
  def postOnly(clientName: String)(onPost: (String, String) => String): ScriptedByMethodHttpFetch =
    new ScriptedByMethodHttpFetch(_ => throw new RuntimeException(s"$clientName uses POST"), onPost)
}
