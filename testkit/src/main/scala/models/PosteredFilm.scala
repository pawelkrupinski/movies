package models

/** A film its sources agree on nothing about but that each has a poster for it. */
object PosteredFilm {
  def of(posters: (Source, String)*): MovieRecord =
    MovieRecord(data = posters.map { case (source, url) => source -> SourceData(posterUrl = Some(url)) }.toMap)
}
