package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.lenient

/** The wire shape of Zyte's `/extract` answer: the upstream's status and its body, base64 encoded. Both are absent when Zyte
 *  answered only metadata (or `browserHtml`); the mapping to the upstream's bytes is [[ZyteClient]]'s. */
object ZyteWire {
  final case class Extract(statusCode: Option[Int], httpResponseBody: Option[String])

  given Reads[Extract] = (lenient[Int]("statusCode") and lenient[String]("httpResponseBody"))(Extract.apply)
}
