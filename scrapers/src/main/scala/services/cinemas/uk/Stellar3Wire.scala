package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.lenient

/** The wire shape of a Stellar3 box office's event search: `records`, each a screening of a show. A record that is no JSON object fails the answer. */
object Stellar3Wire {

  final case class Record(venue: Option[String], showType: Option[String], name: Option[String], webInformation: Option[String],
                          datetime: Option[String], bookUrl: Option[String], videoUrl: Option[String], ageRating: Option[String])

  final case class Search(records: Seq[Record])

  private given Reads[Record] = Reads.JsObjectReads.andThen((
    lenient[String]("venue") and lenient[String]("show_type") and lenient[String]("name") and lenient[String]("web_information") and
      lenient[String]("datetime") and lenient[String]("bookurl") and lenient[String]("video_url") and lenient[String]("age_rating")
  )(Record.apply))

  /** The answer's records; an answer with no `records` array of objects fails. */
  given Reads[Search] = (__ \ "records").read[Seq[Record]].map(Search(_))
}
