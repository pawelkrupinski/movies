package tools

import com.fasterxml.jackson.core.JsonProcessingException
import play.api.libs.json.{JsResult, JsResultException, Json, Reads}

/** A body that may not be JSON (an HTML error page, a challenge, a truncated read): "not JSON" is an answer the caller
 *  acts on, not an error swallowed. Only the parser's own refusal reads as none; anything else is a bug and propagates
 *  (CLAUDE.md, "Errors are seen, calls are total"). */
object JsonText {

  /** `text` read as an `A`: none when it is not JSON (only the parser's own refusal), else the decode's own result, for a caller
   *  that tells "not JSON" from "not an `A`" (a message, a throw). */
  def read[A: Reads](text: String): Option[JsResult[A]] = try Some(Json.parse(text).validate[A]) catch { case _: JsonProcessingException => None }

  /** The value of a decode that must succeed: a mismatch throws the `JsResultException` `as` would have thrown. */
  def orThrow[A](result: JsResult[A]): A = result.fold(errors => throw JsResultException(errors), identity)

  /** [[read]] for a body not yet decoded to text. */
  def read[A: Reads](bytes: Array[Byte]): Option[JsResult[A]] = try Some(Json.parse(bytes).validate[A]) catch { case _: JsonProcessingException => None }

  /** `text` decoded at once as an `A`: none when it is not JSON (only the parser's own refusal) or not an `A`. */
  def decoded[A: Reads](text: String): Option[A] = try Json.parse(text).asOpt[A] catch { case _: JsonProcessingException => None }

  /** [[decoded]] for a body not yet decoded to text. */
  def decoded[A: Reads](bytes: Array[Byte]): Option[A] = try Json.parse(bytes).asOpt[A] catch { case _: JsonProcessingException => None }
}
