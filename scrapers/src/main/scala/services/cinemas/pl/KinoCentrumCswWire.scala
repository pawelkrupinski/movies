package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientSeq}

/** The wire shape of the `csw/v1/cinema-repertoire` answer: a flat array of screenings. The mapping is `KinoCentrumCswClient`'s. */
object KinoCentrumCswWire {

  /** One screening: `date` ("YYYY-MM-DD"), `time` ("HH:MM"), the film's `title`, its page `href` and the `ticketUrl`. */
  final case class Entry(title: Option[String], href: Option[String], date: Option[String], time: Option[String], ticketUrl: Option[String])

  private given Reads[Entry] = (
    lenient[String]("title") and lenient[String]("href") and lenient[String]("date") and lenient[String]("time") and lenient[String]("ticketUrl")
  )(Entry.apply)

  /** The whole answer: a malformed entry dropped on its own; a body that is no array fails (an error page, a WordPress error object). */
  val repertoireReads: Reads[Seq[Entry]] = lenientSeq[Entry]
}
