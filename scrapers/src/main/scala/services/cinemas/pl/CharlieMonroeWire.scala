package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientAt}

/** The wire shape of a schema.org `ScreeningEvent` JSON-LD node on Charlie Monroe's listing page. The mapping to
 *  screenings is `CharlieMonroeClient`'s. */
object CharlieMonroeWire {

  /** One event: `startDate` (ISO with offset), the booking `offers.url` and the film (`workPresented`). */
  final case class ScreeningEvent(startDate: Option[String], bookingUrl: Option[String], work: Work)

  /** The film: its name, ISO `duration`, the year (`dateCreated`, else `copyrightYear`) and its image. */
  final case class Work(name: Option[String], duration: Option[String], year: Option[Int], image: Option[String])

  private given Reads[Work] = (
    lenient[String]("name") and lenient[String]("duration") and
      (lenient[Int]("dateCreated") and lenient[Int]("copyrightYear")).tupled.map((created, copyright) => created.orElse(copyright)) and
      lenient[String]("image")
  )(Work.apply)

  private val NoWork = Work(None, None, None, None)

  given Reads[ScreeningEvent] = (
    lenient[String]("startDate") and lenientAt[String](__ \ "offers" \ "url") and
      (__ \ "workPresented").read[Work].orElse(Reads.pure(NoWork))
  )(ScreeningEvent.apply)
}
