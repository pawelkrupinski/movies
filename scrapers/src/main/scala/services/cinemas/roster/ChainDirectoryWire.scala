package services.cinemas.roster

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.ChainVenueId
import _root_.tools.WireReads.{lenient, lenientObject, lenientSeq, lenientSeqOrEmpty, trimmedText}

/** The wire shapes of the chains' own venue lists (Helios, Cinema City, Multikino), as the chains send them. Every field
 *  the audit tolerates the absence of is an `Option`; the mapping to [[PublishedVenue]]s is [[ChainDirectory]]'s. */
object ChainDirectoryWire {

  /** One venue of Helios's `api/cinema`: the street carries the postcode ("ul. Mostowa 5 43-300"). */
  final case class HeliosCinema(id: Option[String], city: Option[String], street: Option[String], latitude: Option[Double], longitude: Option[Double])

  /** One venue of Cinema City's `cinemas/with-event`. */
  final case class CinemaCityCinema(id: Option[String], address: Option[Address], latitude: Option[Double], longitude: Option[Double])

  final case class Address(city: Option[String], address1: Option[String])

  /** One venue of Multikino's `showings/cinemas`: a group of the list is a letter of the alphabet. */
  final case class MultikinoCinema(venue: Option[ChainVenueId], cinemaName: Option[String])

  private given Reads[HeliosCinema] = (trimmedText("id") and trimmedText("city") and trimmedText("street") and lenient[Double]("latitude") and lenient[Double]("longitude"))(HeliosCinema.apply)

  private given Reads[Address] = (trimmedText("city") and trimmedText("address1"))(Address.apply)

  private given Reads[CinemaCityCinema] =
    (trimmedText("id") and lenientObject[Address]("addressInfo") and lenient[Double]("latitude") and lenient[Double]("longitude"))(CinemaCityCinema.apply)

  private given Reads[MultikinoCinema] = (trimmedText("cinemaId").map(_.map(ChainVenueId(_))) and trimmedText("cinemaName"))(MultikinoCinema.apply)

  /** The list is a JSON array of venues (a malformed one dropped on its own); any other body fails. */
  val heliosReads: Reads[Seq[HeliosCinema]] = lenientSeq[HeliosCinema]

  /** `body.cinemas`; a body without that array fails. */
  val cinemaCityReads: Reads[Seq[CinemaCityCinema]] = (__ \ "body" \ "cinemas").read(using lenientSeq[CinemaCityCinema])

  /** `result[].cinemas[]`: the groups' venues in order; a body without the `result` array fails. */
  val multikinoReads: Reads[Seq[MultikinoCinema]] =
    (__ \ "result").read(using lenientSeq[Seq[MultikinoCinema]](using lenientSeqOrEmpty[MultikinoCinema]("cinemas"))).map(_.flatten)
}
