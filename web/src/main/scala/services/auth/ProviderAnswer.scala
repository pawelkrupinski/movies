package services.auth

import scala.util.Try

import play.api.libs.json.{JsObject, JsValue, Json}

/**
 * What a sign-in error may say about a provider's answer: its shape, never its content. A profile
 * answer is the user's name, email and picture, a token answer may carry tokens, and an exception
 * message reaches the logs.
 */
object ProviderAnswer {
  /** Parses `body`; a body that is not JSON is reported by its length alone (a parser's own message quotes the text). */
  def parse(body: String, answer: String): JsValue =
    Try(Json.parse(body)).getOrElse(throw new RuntimeException(s"$answer response is not JSON (${body.length} characters)"))

  /** The field names a JSON object holds, in order, as `fields: a, b`; never a value. */
  def fields(js: JsValue): String = js match {
    case obj: JsObject => s"fields: ${obj.keys.mkString(", ")}"
    case _             => "not a JSON object"
  }

  /** `<answer> response (2xx) without <field>; fields: …`: sign-in's HttpFetch hands back 2xx bodies only. */
  def missing(answer: String, field: String, js: JsValue): RuntimeException =
    new RuntimeException(s"$answer response (2xx) without $field; ${fields(js)}")

  /** As [[missing]] for a token answer, adding its `error` code (an OAuth code such as `invalid_grant`, never user data). */
  def tokenRefused(answer: String, js: JsValue): RuntimeException = {
    val withoutToken = missing(answer, "access_token", js).getMessage
    new RuntimeException((js \ "error").asOpt[String].fold(withoutToken)(code => s"$withoutToken; error: $code"))
  }
}
