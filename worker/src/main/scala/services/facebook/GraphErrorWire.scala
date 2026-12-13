package services.facebook

import _root_.tools.WireReads.lenient
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The error body of a Graph API answer (`{"error":{"code":100,"message":"..."}}`), as the wire sends it: every field optional. */
object GraphErrorWire {

  final case class Error(code: Option[Int], message: Option[String])

  final case class Body(error: Option[Error])

  given Reads[Error] = (lenient[Int]("code") and lenient[String]("message"))(Error.apply)
  given Reads[Body]  = lenient[Error]("error").map(Body.apply)
}
