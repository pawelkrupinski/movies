package tools

import java.net.URI
import java.util.Locale

/** A URL's host, lower-cased: the name the host breakers, the pacing, the throttle and the question memory key a host by. */
object UrlHost {

  /** `url` as a URI; none for text that is no URI (`URI.create`'s IllegalArgumentException -- "not a URL" is an answer,
   *  not an error; anything else it throws is a bug and propagates). */
  def parsed(url: String): Option[URI] =
    try Some(URI.create(url)) catch { case _: IllegalArgumentException => None }

  /** `url`'s host, lower-cased; none for a URL that does not parse or names no host. */
  def of(url: String): Option[String] =
    parsed(url).flatMap(u => Option(u.getHost)).map(_.toLowerCase(Locale.ROOT))
}
