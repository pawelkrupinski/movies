package tools

import com.fasterxml.jackson.core.JsonProcessingException
import play.api.libs.json.{JsValue, Json, Reads}

/** A body that may not be JSON (an HTML error page, a challenge, a truncated read): "not JSON" is an answer the caller
 *  acts on, not an error swallowed. Only the parser's own refusal reads as none; anything else is a bug and propagates
 *  (CLAUDE.md, "Errors are seen, calls are total"). */
object JsonText {

  def parsed(text: String): Option[JsValue] = try Some(Json.parse(text)) catch { case _: JsonProcessingException => None }

  /** `text` decoded at once as an `A`: none when it is not JSON (only the parser's own refusal) or not an `A`. */
  def decoded[A: Reads](text: String): Option[A] = try Json.parse(text).asOpt[A] catch { case _: JsonProcessingException => None }

  def parsed(bytes: Array[Byte]): Option[JsValue] = try Some(Json.parse(bytes)) catch { case _: JsonProcessingException => None }
}
