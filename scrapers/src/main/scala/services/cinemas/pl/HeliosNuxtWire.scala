package services.cinemas.pl

import play.api.libs.json.*
import services.cinemas.common.WireReads.lenientSeq

/** The wire shape of the values list closing Helios's `window.__NUXT__` function: a JSON array whose scalars the page
 *  body refers to by parameter name. */
object HeliosNuxtWire {

  /** One value as text: a string as it is, a whole number in digits, `None` for anything else (null, a fraction, an object). */
  private val scalar: Reads[Option[String]] =
    Reads.StringReads.map(Option(_))
      .orElse(Reads.JsNumberReads.map(_.value.toBigIntExact.map(_.toString)))
      .orElse(Reads.pure(None))

  /** The values, in order, each as [[scalar]]; not an array fails. */
  val parameterValues: Reads[Seq[Option[String]]] = lenientSeq[Option[String]](using scalar)
}
