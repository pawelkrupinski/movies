package clients

import _root_.tools.WireReads.{lenient, lenientSeqOrEmpty}
import play.api.libs.functional.syntax.*
import models.{ImdbId, TmdbPersonId, WikidataId}
import play.api.libs.json.*

/**
 * The shapes of TMDB's response bodies, as the wire sends them: one case class per object, every field optional
 * (a missing or odd field is "unknown", see [[tools.WireReads]]). [[TmdbResponses]] maps them to the client's own values; no
 * domain type is decoded from a body directly.
 */
object TmdbWire {

  /** A film row of a search, a find or a movie's credits: `id`, `title`, ... */
  final case class FilmRow(id: Option[Int], title: Option[String], originalTitle: Option[String], releaseDate: Option[String],
                           popularity: Option[Double], overview: Option[String])

  /** A person (search) or a changed film (change list): its id and, for a person, its known-for department. */
  final case class IdRow(id: Option[Int], knownForDepartment: Option[String])

  /** A page of results: a search, a person search or a change list. */
  final case class Page[R](results: Seq[R], totalPages: Option[Int])

  /** A find-by-external-id's film rows. */
  final case class Find(movieResults: Seq[FilmRow])

  /** One film of a person's credits: the film row and the department the person worked it in. */
  final case class PersonCredit(department: Option[String], film: FilmRow)

  /** A person's movie credits. */
  final case class PersonCredits(crew: Seq[PersonCredit])

  /** One crew member of a movie. */
  final case class CrewRow(id: Option[Int], job: Option[String], name: Option[String], originalName: Option[String])

  /** One cast member of a movie. */
  final case class CastRow(order: Option[Int], name: Option[String])

  /** A movie's credits (its own `/credits` body, or the block appended to its details). */
  final case class MovieCredits(crew: Seq[CrewRow], cast: Seq[CastRow])

  /** The value of an edited key: the credit it names. */
  final case class EditValue(job: Option[String], personId: Option[TmdbPersonId], department: Option[String])

  /** One edit of a key. */
  final case class EditItem(language: Option[String], value: Option[EditValue], originalValue: Option[EditValue])

  /** One changed key of a movie, with its edits. */
  final case class Change(key: Option[String], items: Seq[EditItem])

  /** A movie's edits in a window. */
  final case class Changes(changes: Seq[Change])

  /** One poster variant of `/images`. */
  final case class PosterRow(filePath: Option[String], language: Option[String], aspectRatio: Option[Double],
                             voteAverage: Option[Double], width: Option[Int], voteCount: Option[Int])

  /** A movie's `/images` body. */
  final case class Images(posters: Seq[PosterRow])

  /** An object known by its name: a production country, a genre. */
  final case class Named(name: Option[String])

  /** One alternative title of a movie. */
  final case class AltTitle(country: Option[String], kind: Option[String], title: Option[String])

  /** The `alternative_titles` block. */
  final case class AltTitles(titles: Seq[AltTitle])

  /** One release of a country, with its certification. */
  final case class Release(certification: Option[String])

  /** A country's releases. */
  final case class CountryReleases(country: Option[String], releaseDates: Seq[Release])

  /** The `release_dates` block, the same either as its own body or appended to a movie's details. */
  final case class ReleaseDates(results: Seq[CountryReleases])

  /** A movie's details: `/movie/{id}` with whichever blocks `append_to_response` asked for. */
  final case class Movie(title: Option[String], originalTitle: Option[String], overview: Option[String], runtime: Option[Int],
                         releaseDate: Option[String], posterPath: Option[String], credits: Option[MovieCredits],
                         productionCountries: Seq[Named], genres: Seq[Named], alternativeTitles: Option[AltTitles],
                         releaseDates: Option[ReleaseDates])

  /** A movie's `/external_ids` body. */
  final case class ExternalIds(imdbId: Option[ImdbId], wikidataId: Option[WikidataId])

  given Reads[TmdbPersonId] = Reads.of[Int].map(TmdbPersonId(_))
  given Reads[ImdbId] = Reads.of[String].map(ImdbId(_))
  given Reads[WikidataId] = Reads.of[String].map(WikidataId(_))
  given Reads[FilmRow] = (lenient[Int]("id") and lenient[String]("title") and lenient[String]("original_title") and
    lenient[String]("release_date") and lenient[Double]("popularity") and lenient[String]("overview"))(FilmRow.apply)
  given Reads[IdRow] = (lenient[Int]("id") and lenient[String]("known_for_department"))(IdRow.apply)
  given pageReads: [R: Reads] => Reads[Page[R]] = (lenientSeqOrEmpty[R]("results") and lenient[Int]("total_pages"))((rows, pages) => Page(rows, pages))
  given Reads[Find] = lenientSeqOrEmpty[FilmRow]("movie_results").map(Find.apply)
  given Reads[PersonCredit] = (lenient[String]("department") and Reads.of[FilmRow])(PersonCredit.apply)
  given Reads[PersonCredits] = lenientSeqOrEmpty[PersonCredit]("crew").map(PersonCredits.apply)
  given Reads[CrewRow] = (lenient[Int]("id") and lenient[String]("job") and lenient[String]("name") and
    lenient[String]("original_name"))(CrewRow.apply)
  given Reads[CastRow] = (lenient[Int]("order") and lenient[String]("name"))(CastRow.apply)
  given Reads[MovieCredits] = (lenientSeqOrEmpty[CrewRow]("crew") and lenientSeqOrEmpty[CastRow]("cast"))(MovieCredits.apply)
  given Reads[EditValue] = (lenient[String]("job") and lenient[TmdbPersonId]("person_id") and lenient[String]("department"))(EditValue.apply)
  given Reads[EditItem] = (lenient[String]("iso_639_1") and lenient[EditValue]("value") and
    lenient[EditValue]("original_value"))(EditItem.apply)
  given Reads[Change] = (lenient[String]("key") and lenientSeqOrEmpty[EditItem]("items"))(Change.apply)
  given Reads[Changes] = lenientSeqOrEmpty[Change]("changes").map(Changes.apply)
  given Reads[PosterRow] = (lenient[String]("file_path") and lenient[String]("iso_639_1") and lenient[Double]("aspect_ratio") and
    lenient[Double]("vote_average") and lenient[Int]("width") and lenient[Int]("vote_count"))(PosterRow.apply)
  given Reads[Images] = lenientSeqOrEmpty[PosterRow]("posters").map(Images.apply)
  given Reads[Named] = lenient[String]("name").map(Named.apply)
  given Reads[AltTitle] = (lenient[String]("iso_3166_1") and lenient[String]("type") and lenient[String]("title"))(AltTitle.apply)
  given Reads[AltTitles] = lenientSeqOrEmpty[AltTitle]("titles").map(AltTitles.apply)
  given Reads[Release] = lenient[String]("certification").map(Release.apply)
  given Reads[CountryReleases] = (lenient[String]("iso_3166_1") and lenientSeqOrEmpty[Release]("release_dates"))(CountryReleases.apply)
  given Reads[ReleaseDates] = lenientSeqOrEmpty[CountryReleases]("results").map(ReleaseDates.apply)
  given Reads[Movie] = (lenient[String]("title") and lenient[String]("original_title") and lenient[String]("overview") and
    lenient[Int]("runtime") and lenient[String]("release_date") and lenient[String]("poster_path") and
    lenient[MovieCredits]("credits") and lenientSeqOrEmpty[Named]("production_countries") and lenientSeqOrEmpty[Named]("genres") and
    lenient[AltTitles]("alternative_titles") and lenient[ReleaseDates]("release_dates"))(Movie.apply)
  given Reads[ExternalIds] = (lenient[ImdbId]("imdb_id") and lenient[WikidataId]("wikidata_id"))(ExternalIds.apply)
}
