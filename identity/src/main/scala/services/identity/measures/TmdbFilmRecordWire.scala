package services.identity.measures

import models.ImdbId
import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.JsonText
import tools.WireReads.{holds, lenient, lenientAt, lenientObject, presentAs}

/** The wire shapes of TMDB's answers about one film as [[TmdbFilmRecord]] reads them: a `/movie/{id}` body (full, or as
 *  the identity store cuts it down, `TmdbNormalizer.minimal`), and its `release_dates` block. Every field optional: an
 *  absent, null or mistyped one is unknown ([[tools.WireReads]]), and every `Reads` here succeeds on any JSON, a value
 *  that is no object holding no field. Where the record reads whether a key is there at all (a `credits` block marks the
 *  localized answer), its presence is kept beside its value. */
object TmdbFilmRecordWire {

  /** One crew member: the job and the name. */
  final case class Crew(job: Option[String], name: Option[String])
  /** One billed cast member: the billing order and the name. */
  final case class CastMember(order: Option[Int], name: Option[String])
  /** A `credits` block: whether it holds a `crew` key at all, its crew and its cast, each `None` unless an array. */
  final case class Credits(holdsCrew: Boolean, crew: Option[Seq[Crew]], cast: Option[Seq[CastMember]])

  /** One release a `release_dates` result dates: TMDB's release `type`, its day, its note and its certificate. */
  final case class DatedRelease(releaseType: Option[Int], releaseDate: Option[String], note: Option[String], certification: Option[String])
  /** One result of a `release_dates` block: its country (ISO-3166-1) and the releases dated there. */
  final case class CountryReleases(country: Option[String], releases: Seq[DatedRelease])
  /** A `release_dates` block: its results. */
  final case class ReleaseDates(results: Seq[CountryReleases])

  /** What an answer says of the film's releases: TMDB's whole `release_dates` block (`Some` whenever the key is there,
   *  whatever it holds), or the three fields a cut-down record keeps of it. */
  final case class Releases(dates: Option[ReleaseDates], countries: Option[String], releases: Option[String], certificates: Option[String])

  /** One answer. `title` and `credits` keep their presence beside their value: the record takes an answer holding a
   *  title as one about the film, and one holding credits as the localized one. An empty `imdb_id` is none. */
  final case class Answer(
      holdsTitle: Boolean, title: Option[String], originalTitle: Option[String], holdsCredits: Boolean, credits: Option[Credits],
      holdsCrew: Boolean, crew: Option[Seq[Crew]], alternativeTitles: Seq[String], productionCountries: Seq[String],
      originCountry: Seq[String], imdbId: Option[ImdbId], runtime: Option[Int], popularity: Option[Double],
      releaseDate: Option[String], releases: Releases, tagline: Option[String], originalLanguage: Option[String],
      genres: Option[Seq[Option[TmdbGenreId]]], overviewWords: Option[Seq[Int]], overview: Option[String])

  given Reads[Crew]       = (lenient[String]("job") and lenient[String]("name"))(Crew.apply)
  given Reads[CastMember] = (lenient[Int]("order") and lenient[String]("name"))(CastMember.apply)
  given Reads[Credits]    = (holds("crew") and lenient[Seq[Crew]]("crew") and lenient[Seq[CastMember]]("cast"))(Credits.apply)

  given Reads[DatedRelease]    = (lenient[Int]("type") and lenient[String]("release_date") and lenient[String]("note") and
    lenient[String]("certification"))(DatedRelease.apply)
  given Reads[CountryReleases] = (lenient[String]("iso_3166_1") and
    lenient[Seq[DatedRelease]]("release_dates").map(_.getOrElse(Nil)))(CountryReleases.apply)
  given Reads[ReleaseDates]    = lenient[Seq[CountryReleases]]("results").map(results => ReleaseDates(results.getOrElse(Nil)))

  given Reads[Releases] = (presentAs[ReleaseDates]("release_dates") and lenient[String](TmdbFilmRecord.ReleaseCountries) and
    lenient[String](TmdbFilmRecord.Releases) and lenient[String](TmdbFilmRecord.CertificatesField))(Releases.apply)

  /** The `field` of each element of the array at `path` that holds it as a string; none when `path` holds no array. */
  private def texts(path: JsPath, field: String): Reads[Seq[String]] =
    lenientAt[Seq[Option[String]]](path)(using Reads.seq(using lenient[String](field))).map(_.toSeq.flatten.flatten)

  private val body: Reads[Answer] = (
    holds("title") and lenient[String]("title") and lenient[String]("original_title") and holds("credits") and
    lenientObject[Credits]("credits") and holds("crew") and lenient[Seq[Crew]]("crew") and
    texts(__ \ "alternative_titles" \ "titles", "title") and texts(__ \ "production_countries", "iso_3166_1") and
    lenient[Seq[String]]("origin_country").map(_.getOrElse(Nil)) and lenient[String]("imdb_id").map(_.filter(_.nonEmpty).map(ImdbId(_))) and lenient[Int]("runtime") and
    lenient[Double]("popularity") and lenient[String]("release_date") and summon[Reads[Releases]] and lenient[String]("tagline") and
    lenient[String]("original_language") and lenient[Seq[Option[TmdbGenreId]]]("genres")(using Reads.seq(using lenient[Int]("id").map(_.map(TmdbGenreId(_))))) and
    lenient[Seq[Int]](TmdbFilmRecord.OverviewWords) and lenient[String]("overview"))(Answer.apply)

  /** An answer; a body a recorder wrapped as `{"text": …}` read from its text, unless that text is no JSON (then the
   *  wrapper itself is read). */
  given Reads[Answer] = lenient[String]("text").flatMap(text => text.flatMap(JsonText.decoded(_)(using body)).fold(body)(Reads.pure(_)))
}
