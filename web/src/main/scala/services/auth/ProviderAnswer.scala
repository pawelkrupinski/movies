package services.auth


import play.api.libs.json.Reads
import services.auth.AuthWire.TokenAnswer
import tools.JsonText

/**
 * What a sign-in error may say about a provider's answer: its shape, never its content. A profile
 * answer is the user's name, email and picture, a token answer may carry tokens, and an exception
 * message reaches the logs.
 */
object ProviderAnswer {
  /** The field names a JSON object answer holds, in order; none for an answer that is no object. Never a value. */
  final case class Shape(keys: Option[Seq[String]]) {
    /** `fields: a, b`, or `not a JSON object`. */
    def describe: String = keys.fold("not a JSON object")(names => s"fields: ${names.mkString(", ")}")
  }

  /** An answer decoded as `A`, with its [[Shape]] for an error message. */
  final case class Answer[A](wire: A, shape: Shape)

  private val shapeReads: Reads[Shape] =
    Reads.JsObjectReads.map(obj => Shape(Some(obj.keys.toSeq))).orElse(Reads.pure(Shape(None)))

  private def answerReads[A](using wire: Reads[A]): Reads[Answer[A]] =
    Reads(js => wire.reads(js).flatMap(value => shapeReads.reads(js).map(Answer(value, _))))

  /** Parses `body` as an `A`; a body that is not JSON is reported by its length alone (a parser's own message quotes the text). */
  def parse[A: Reads](body: String, answer: String): Answer[A] =
    JsonText.orThrow(JsonText.read[Answer[A]](body)(using answerReads[A]).getOrElse(throw new RuntimeException(s"$answer response is not JSON (${body.length} characters)")))

  /** `<answer> response (2xx) without <field>; fields: …`: sign-in's HttpFetch hands back 2xx bodies only. */
  def missing(answer: String, field: String, shape: Shape): RuntimeException =
    new RuntimeException(s"$answer response (2xx) without $field; ${shape.describe}")

  /** As [[missing]] for a token answer, adding its `error` code (an OAuth code such as `invalid_grant`, never user data). */
  def tokenRefused(answer: String, token: Answer[TokenAnswer]): RuntimeException = {
    val withoutToken = missing(answer, "access_token", token.shape).getMessage
    new RuntimeException(token.wire.error.fold(withoutToken)(code => s"$withoutToken; error: $code"))
  }
}
