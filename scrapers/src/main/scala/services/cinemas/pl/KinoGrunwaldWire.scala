package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.SiteFilmId
import services.cinemas.common.WireReads.{lenient, lenientSeqField, trimmedText}

/** The wire shapes of Kino Grunwald's `data/repertuar.json`. The mapping to films is `KinoGrunwaldClient`'s. */
object KinoGrunwaldWire {

  /** The whole programme: films, screenings (a malformed entry of either dropped on its own) and the cinema weeks (Fridays,
   *  "yyyy-MM-dd") planned but not published. */
  final case class Feed(movies: Seq[Movie], screenings: Seq[Screening], draftWeeks: Seq[String])

  /** A `movies[]` entry; the text fields are trimmed, blank reading as absent. */
  final case class Movie(id: Option[SiteFilmId], title: Option[String], poster: Option[String], genre: Option[String], duration: Option[Int],
                         ageRating: Option[String], description: Option[String], trailerUrl: Option[String], version: Option[String])

  /** A `screenings[]` entry; `draft` is true only for a literal `true`. */
  final case class Screening(movieId: Option[SiteFilmId], date: Option[String], time: Option[String], draft: Boolean)

  private given Reads[Movie] = (
    lenient[String]("id").map(_.map(SiteFilmId(_))) and trimmedText("title") and trimmedText("poster") and trimmedText("genre") and lenient[Int]("duration") and
      trimmedText("ageRating") and trimmedText("description") and trimmedText("trailerUrl") and trimmedText("version")
  )(Movie.apply)

  private given Reads[Screening] = (
    lenient[String]("movieId").map(_.map(SiteFilmId(_))) and lenient[String]("date") and lenient[String]("time") and
      lenient[Boolean]("draft").map(_.contains(true))
  )(Screening.apply)

  given Reads[Feed] = (
    lenientSeqField[Movie]("movies").map(_.getOrElse(Seq.empty)) and lenientSeqField[Screening]("screenings").map(_.getOrElse(Seq.empty)) and
      lenientSeqField[String]("draftWeeks").map(_.getOrElse(Seq.empty))
  )(Feed.apply)
}
