package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenientSeqField, lenient, trimmedText}

/** The wire shapes of the iKsoris "Moduł Internet STARTER" endpoints. The mapping to films is `IksorisCalendarClient`'s. */
object IksorisWire {

  /** A month calendar's answer: the rendered calendar, absent for anything else (`{"status":"error"}`). */
  final case class Calendar(html: Option[String])

  /** A day's answer: its showings, absent when the reply has no `data` array. */
  final case class Day(showings: Option[Seq[Showing]])

  /** One showing; every text trimmed, blank reading as absent: `wydarzenie` the title, `czas` ("YYYY-MM-DD HH:MM"), the `terminUrl`,
   *  the language `jezyk` and the description `wydarzenieOpis`. */
  final case class Showing(title: Option[String], when: Option[String], bookingUrl: Option[String], language: Option[String],
                           synopsis: Option[String])

  given Reads[Calendar] = lenient[String]("kalendarzHtml").map(Calendar(_))

  private given Reads[Showing] = (
    trimmedText("wydarzenie") and trimmedText("czas") and trimmedText("terminUrl") and trimmedText("jezyk") and trimmedText("wydarzenieOpis")
  )(Showing.apply)

  given Reads[Day] = lenientSeqField[Showing]("data").map(Day(_))
}
