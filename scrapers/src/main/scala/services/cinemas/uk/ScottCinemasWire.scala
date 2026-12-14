package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{allOrEmpty, lenient}

/** The wire shape of a Scott Cinemas time's `data-tip` JSON: its `screen` (a number or a name) and its `features`, each a `{"t": label}` object. A tip that is no object has none. */
object ScottCinemasWire {

  final case class Feature(label: Option[String])
  final case class Tip(screen: Option[String], features: Seq[Feature])

  /** A feature is a JSON object (anything else voids the whole list), its label its `t`. */
  private given Reads[Feature] = Reads.JsObjectReads.andThen(lenient[String]("t").map(Feature(_)))

  /** The screen as an int or a text; an int is read first, as the number it prints. */
  private val screen: Reads[Option[String]] =
    (lenient[Int]("screen") and lenient[String]("screen"))((number, text) => number.map(_.toString).orElse(text))

  given Reads[Tip] = (screen and allOrEmpty[Feature]("features"))(Tip.apply)
}
