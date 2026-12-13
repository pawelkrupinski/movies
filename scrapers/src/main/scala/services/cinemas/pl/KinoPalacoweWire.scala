package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientAt}

/** The wire shapes of Kino Pałacowe's calendar API (`/public/api/calendar/`), as the site sends them. The mapping to
 *  screenings is `KinoPalacoweClient`'s. */
object KinoPalacoweWire {

  /** One calendar page: its days (each with subsections of entries) and whether another page follows (absent or malformed `next` reads as no). */
  final case class Page(hasNext: Boolean, results: Option[Seq[Day]])

  final case class Day(subsections: Option[Seq[Subsection]])

  final case class Subsection(entries: Option[Seq[Entry]])

  /** One listed event; `photoLarge` is `photo.sizes.lg` and `photoImage` is `photo.image`. */
  final case class Entry(url: Option[String], ticketType: Option[Int], title: Option[String], startDate: Option[String],
                         startTime: Option[String], photoLarge: Option[String], photoImage: Option[String],
                         category: Option[String], lead: Option[String], duration: Option[Int], runtime: Option[Int],
                         length: Option[Int], ticketUrl: Option[String])

  private given Reads[Entry] = (
    lenient[String]("url") and lenient[Int]("ticket_type") and lenient[String]("title") and lenient[String]("start_date") and
      lenient[String]("start_time") and lenientAt[String](__ \ "photo" \ "sizes" \ "lg") and lenientAt[String](__ \ "photo" \ "image") and
      lenient[String]("category") and lenient[String]("lead") and lenient[Int]("duration") and lenient[Int]("runtime") and
      lenient[Int]("length") and lenient[String]("ticket_url")
  )(Entry.apply)

  private given Reads[Subsection] = lenient[Seq[Entry]]("entries").map(Subsection(_))
  private given Reads[Day]        = lenient[Seq[Subsection]]("subsections").map(Day(_))

  given Reads[Page] = (lenient[Boolean]("next").map(_.getOrElse(false)) and lenient[Seq[Day]]("results"))(Page.apply)
}
