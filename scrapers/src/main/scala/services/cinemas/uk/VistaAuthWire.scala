package services.cinemas.uk

import play.api.libs.json.*
import _root_.tools.WireReads.lenient

/** The wire shapes [[VistaAuthHarvester]] reads: a Vista bearer token's JWT claims and Zyte's `browserHtml` extract answer. */
object VistaAuthWire {

  /** The JWT payload: `exp`, the expiry in epoch seconds. */
  final case class Claims(exp: Option[Long])

  /** Zyte's extract answer: the rendered page. */
  final case class BrowserHtml(browserHtml: Option[String])

  given Reads[Claims]      = lenient[Long]("exp").map(Claims(_))
  given Reads[BrowserHtml] = lenient[String]("browserHtml").map(BrowserHtml(_))
}
