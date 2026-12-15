package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteTmdbId, YoutubeVideoId}
import _root_.tools.WireReads.{entries, holds, lenient, lenientAt, lenientSeqOrEmpty, presentAs, trimmedText, trimmedTextAt}

/** The wire shapes of an Indy Systems venue's GraphQL answers: the envelope, the day list's value and, for each day alias, its showings with their film.
 *  Every field is optional and every element decodes whatever its JSON type (a value that is no object has no fields), so a reader fails only on what it needs and the answer lacks.
 *  The mapping is [[IndyShowingsParser]]'s. */
object IndyWire {

  /** A film as a showing carries it: its key (`id`, as sent), its name, its credits and everything the page prints. Credit lines stay one comma-separated text. */
  final case class Film(key: Option[String], name: Option[String], duration: Option[Int], releaseDate: Option[String], countryOfOrigin: Option[String], genre: Option[String],
                        posterImage: Option[String], urlSlug: Option[String], synopsis: Option[String], starring: Option[String], directedBy: Option[String],
                        trailerYoutubeId: Option[YoutubeVideoId], rating: Option[String], tmdbId: Option[SiteTmdbId])

  /** A badge of a showing: its title. */
  final case class Badge(title: Option[String])

  /** A showing: whether it is published (a `true`; anything else is not), its UTC instant, its key (`id`, as sent), its screen's name, its badges and its film; no film when the showing holds no `movie` key. */
  final case class Showing(published: Boolean, time: Option[String], key: Option[String], screenName: Option[String], badges: Seq[Badge], film: Option[Film])

  /** One day's alias: its showings. */
  final case class Day(showings: Seq[Showing])

  /** The answer's `data`: the day list's text (`datesWithShowing.value`) and the day aliases in the answer's order, none when `data` is no object. */
  final case class Payload(datesValue: Option[String], days: Option[Seq[(String, Day)]])

  /** The answer: whether it carries an `errors` or `error` key (a null one included) and its `data`, none when the answer holds no such key. */
  final case class Answer(failed: Boolean, payload: Option[Payload])

  given Reads[Film] =
    (lenient[String]("id") and trimmedText("name") and lenient[Int]("duration") and trimmedText("releaseDate") and trimmedText("countryOfOrigin") and trimmedText("genre") and
      trimmedText("posterImage") and trimmedText("urlSlug") and trimmedText("synopsis") and trimmedText("starring") and trimmedText("directedBy") and
      trimmedText("trailerYoutubeId").map(_.map(YoutubeVideoId(_))) and trimmedText("rating") and trimmedText("tmdbId").map(_.map(SiteTmdbId(_))))(Film.apply)

  given Reads[Badge] = trimmedText("title").map(Badge(_))

  given Reads[Showing] =
    (lenient[Boolean]("published").map(_.contains(true)) and lenient[String]("time") and lenient[String]("id") and trimmedTextAt(__ \ "screen" \ "name") and lenientSeqOrEmpty[Badge]("showingBadges") and
      presentAs[Film]("movie"))(Showing.apply)

  given Reads[Day] = lenientSeqOrEmpty[Showing]("data").map(Day(_))

  given Reads[Payload] =
    (lenientAt[String](__ \ "datesWithShowing" \ "value") and Reads(js => JsSuccess(js.asOpt(using entries[Day]))))(Payload.apply)

  given Reads[Answer] =
    (holds("errors") and holds("error") and presentAs[Payload]("data"))((errors, error, payload) => Answer(errors || error, payload))
}
