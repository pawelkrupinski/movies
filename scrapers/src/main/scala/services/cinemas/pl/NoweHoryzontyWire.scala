package services.cinemas.pl

import play.api.libs.json.*
import services.cinemas.common.WireReads.lenient

/** The wire shape of Nowe Horyzonty's `rep.json`: one day's `lista` HTML blob. The mapping is `NoweHoryzontyClient`'s. */
object NoweHoryzontyWire {

  final case class Day(lista: Option[String])

  given Reads[Day] = lenient[String]("lista").map(Day(_))
}
