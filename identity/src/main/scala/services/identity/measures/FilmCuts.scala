package services.identity.measures

import models.{ImdbId, TmdbId}
import services.identity.vocabulary.ClasspathResource

/** The cuts of a film cinemas bill at their own running time (`identity-film-cuts.tsv`, hand-kept, each row citing
 *  its source): TMDB keeps ONE record per film at its theatrical runtime — "The Return of the King" at 201 minutes,
 *  none for the 263-minute extended edition; "Apocalypse Now" at 147, none for the Final Cut (183) or Redux (202) —
 *  and no source we read names a cut's runtime machine-readably for every film. A listing stating a cut's runtime
 *  runs as the film: the runtime comparison reads the film's runtime NEAREST the listing's, its theatrical one or a
 *  cut's ([[IdentityMeasures.listingFilm]]'s `runtime.delta`, and the agreement's running-time vote).
 *
 *  Keyed by the film's IMDb number ([[Film.imdbNumber]]), which a TMDB record and an IMDb or Wikidata
 *  record of the film all carry; the table's tmdbId column is for the reader. */
object FilmCuts {

  /** One cut of a film: its label ("Extended Edition", "Final Cut"), its running time in minutes, where it is stated. */
  final case class Cut(tmdbId: TmdbId, imdbId: ImdbId, label: String, runtime: Int, source: String)

  val Resource = "identity-film-cuts.tsv"

  /** Lines `<tmdbId>\t<imdbId>\t<label>\t<minutes>\t<source URL>`; `#` starts a comment. */
  def parse(lines: Iterator[String]): Map[Int, Seq[Cut]] =
    ClasspathResource.rows(lines).map(_.split("\t").map(_.trim)).collect {
      case Array(tmdbId, imdbId, label, minutes, source) if IdentityMeasures.imdbNumber(ImdbId(imdbId)) > 0 =>
        Cut(TmdbId(tmdbId.toInt), ImdbId(imdbId), label, minutes.toInt, source)
    }.toSeq.groupBy(cut => IdentityMeasures.imdbNumber(cut.imdbId))

  /** The table on the classpath, by IMDb number. */
  lazy val table: Map[Int, Seq[Cut]] = parse(ClasspathResource.lines(Resource).iterator)

  /** The cuts the table names of the film IMDb numbers `imdbNumber` (0, no IMDb id: none, the table keeping only positive numbers). */
  def of(imdbNumber: Int): Seq[Cut] = table.getOrElse(imdbNumber, Nil)
}
