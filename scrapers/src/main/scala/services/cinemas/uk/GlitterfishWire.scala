package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientSeqOrEmpty}

/** The wire shapes of a Glitterfish cinema site's film data (The Light, Parkway): the miniguide script's `Schedule`, the Parkway listing's guide array and the
 *  `ScheduleBrowser` date arrays of The Light's pages all print films of one shape, each with its dates, each date its sessions (straight under it, or grouped by
 *  format). Every field is optional and an entry of any shape decodes (all unknown); the mapping is [[GlitterfishGuideParser]]'s. */
object GlitterfishWire {

  final case class Collection(title: Option[String])

  /** A screening: the booking `BOID`, its clock (`Display`, "18.40"), its ticket page (`Url`, blank where the film page books it) and its format tags. */
  final case class Session(boid: Option[String], display: Option[String], url: Option[String], formatDisplay: Option[String], collections: Seq[Collection])

  /** A format group of a day's sessions (Parkway): the format and its sessions. */
  final case class FormatGroup(format: Option[String], sessions: Seq[Session])

  /** A day: its `Key` ("20261203"), the sessions printed straight under it and the format groups holding more. */
  final case class Date(key: Option[String], sessions: Seq[Session], formats: Seq[FormatGroup])

  final case class Film(url: Option[String], title: Option[String], runtime: Option[String], cert: Option[String], dates: Seq[Date])

  /** The miniguide script's JSON object: its `Schedule`, none when it has no such array. */
  final case class Miniguide(schedule: Option[Seq[Film]])

  private given Reads[Collection]  = lenient[String]("Title").map(Collection(_))
  private given Reads[Session]     =
    (lenient[String]("BOID") and lenient[String]("Display") and lenient[String]("Url") and lenient[String]("FormatDisplay") and lenientSeqOrEmpty[Collection]("Collections"))(Session.apply)
  private given Reads[FormatGroup] = (lenient[String]("Format") and lenientSeqOrEmpty[Session]("Sessions"))(FormatGroup.apply)
  given Reads[Date]                = (lenient[String]("Key") and lenientSeqOrEmpty[Session]("Sessions") and lenientSeqOrEmpty[FormatGroup]("Formats"))(Date.apply)
  given Reads[Film]                =
    (lenient[String]("Url") and lenient[String]("Title") and lenient[String]("Runtime") and lenient[String]("Cert") and lenientSeqOrEmpty[Date]("Dates"))(Film.apply)
  given Reads[Miniguide]           = lenient[Seq[Film]]("Schedule").map(Miniguide(_))
}
