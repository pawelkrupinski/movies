package services.cinemas.pl

import play.api.libs.json.*

/** The wire shape of a Modern Events Calendar `mec_<skin>_load_month` answer: an object whose string values are HTML
 *  fragments (which field holds the day lists differs by skin). The mapping is `ModernEventsCalendarClient`'s. */
object ModernEventsWire {

  /** The string-valued fields of the answer, in the order sent; the other values hold no markup. */
  final case class Month(fragments: Seq[String])

  given Reads[Month] = Reads.JsObjectReads.map(answer => Month(answer.fields.toSeq.flatMap((_, value) => value.asOpt[String])))
}
