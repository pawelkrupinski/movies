package services.cinemas

import scala.io.{Codec, Source}
import scala.util.Using

/** A chain's venue map (`docs/venue-maps`): a row a venue, its site id first and our case object third. */
object VenueMap {
  /** Site id → case object, skipping comments and the rows we deliberately don't model (marked UNMATCHED). */
  def at(path: String): Map[String, String] =
    Using.resource(Source.fromFile(path)(using Codec.UTF8))(_.getLines().filterNot(line => line.startsWith("#") || line.trim.isEmpty)
      .map(_.split("\t", -1)).collect { case Array(siteId, _, caseObject, _*) if caseObject != "UNMATCHED" => siteId -> caseObject }.toMap)
}
