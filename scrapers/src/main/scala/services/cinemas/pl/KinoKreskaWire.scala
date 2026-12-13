package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.lenient

/** The wire shape of the SFR terms endpoint's envelope. The mapping is `KinoKreskaClient`'s. */
object KinoKreskaWire {

  /** `status` (0 is success), `items` (the rendered tiles, trimmed) and `allItemsAmount`. */
  final case class Envelope(status: Option[Int], items: Option[String], allItemsAmount: Option[Int])

  given Reads[Envelope] = (
    lenient[Int]("status") and lenient[String]("items").map(_.map(_.trim)) and lenient[Int]("allItemsAmount")
  )(Envelope.apply)
}
