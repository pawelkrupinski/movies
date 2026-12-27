package tools

import play.api.libs.json.JsReadable
import tools.Spaces.trimmed

/**
 * Read a JSON scalar the way every scraper wants it. [[text]]: a feed's string field, trimmed, and absent when it is
 * missing, not a string, or blank — what every client means by "the field's value" (a wire DTO's field reads it as
 * [[WireReads.trimmedText]]; a score published as a number or numeric text, as [[WireReads.numberOrText]]).
 */
object JsonScalars {

  /** The string at `js`, trimmed; `None` when it is missing, not a string, or blank. */
  def text(js: JsReadable): Option[String] = js.asOpt[String].map(_.trimmed).filter(_.nonEmpty)
}
