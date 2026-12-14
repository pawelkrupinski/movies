package services.cinemas.uk

import play.api.libs.json.*
import _root_.tools.WireReads.lenient

/** The wire shape of the Jacro cinema plugin's `jacro_filter_result` answer (WTW Cinemas and the Jacro-plugin sites): one `html` string holding a card per film. */
object JacroAnswerWire {

  final case class Answer(html: Option[String])

  given Reads[Answer] = lenient[String]("html").map(Answer(_))
}
