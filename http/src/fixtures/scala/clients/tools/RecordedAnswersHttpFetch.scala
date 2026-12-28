package clients.tools

import tools.{HttpFetch, HttpStatusException}

/** An `HttpFetch` for an upstream that holds only recordings: a GET answered by `recordedGet(url)` and a POST by
 *  `recordedPost(url, body)`, each `None` where the recording has nothing, which is the 404 of a page the upstream does not
 *  have (a typed [[HttpStatusException]], as `RealHttpFetch` throws it). [[ScriptedByMethodHttpFetch]]'s twin for a spec
 *  whose subject reads "found, or not there" -- a TMDB / IMDb / Wikidata lookup of a recorded film. */
open class RecordedAnswersHttpFetch(recordedGet: String => Option[String], recordedPost: (String, String) => Option[String] = (_, _) => None)
    extends HttpFetch {
  override def get(url: String): String = recordedGet(url).getOrElse(throw new HttpStatusException(404, "GET", url, None))
  override def post(url: String, body: String, contentType: String): String =
    recordedPost(url, body).getOrElse(throw new HttpStatusException(404, "POST", url, None))
}
