package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientSeq}

/** The wire shape of a TicketManager box office's calendar feed. The mapping is `TicketManagerFeed`'s. */
object TicketManagerWire {

  /** One event: `title` is an HTML fragment (title, hour, booking link, poster) and `date` a timestamp. */
  final case class Record(title: Option[String], date: Option[String])

  private given Reads[Record] = (lenient[String]("title") and lenient[String]("date"))(Record.apply)

  /** The feed: an array, a malformed record dropped on its own; anything but an array fails. */
  val feedReads: Reads[Seq[Record]] = lenientSeq[Record]
}
