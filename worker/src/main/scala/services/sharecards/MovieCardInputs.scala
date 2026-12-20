package services.sharecards

import models.{Country, ResolvedMovie}
import tools.{ShareCardText, SynopsisMarkdown}

/** Reads a film's [[ShareCardInputs]] off the film the web serves: what the card draws is the film's own fields, so the card value
 *  keeps no knowledge of the film's or the country's shape. */
object MovieCardInputs {
  /** The inputs of `movie`'s card for `country` — the same fields the web's card drew: the
   *  city-independent synopsis (a card is per film, not per city) without its markdown emphasis,
   *  and the director line with its label in the deployment's language. */
  def of(movie: ResolvedMovie, country: Country): ShareCardInputs = {
    // The deployment's own language: the in-page switch swaps copy client-side, and a crawler fetching
    // `og:image` sees the page in the deployment's language, so there is one card per film.
    val lang = country.language.getLanguage
    ShareCardInputs(
      filmId         = movie._id,
      lang           = lang,
      title          = movie.title,
      year           = movie.releaseYear,
      genres         = movie.genres,
      posterUrls     = candidates(movie.posterUrl.toSeq ++ movie.fallbackPosterUrls),
      imdb           = movie.ratings.imdb,
      metascore      = movie.ratings.metascore,
      rottenTomatoes = movie.ratings.rottenTomatoes,
      filmweb        = movie.ratings.filmweb,
      director       = Some(movie.directors.mkString(", ")).filter(_.nonEmpty).map(d => s"${ShareCardText.directorLabel(lang)}: $d"),
      synopsis       = movie.synopsis.map(SynopsisMarkdown.strip).map(_.trim).filter(_.nonEmpty),
      host           = country.shareHost
    )
  }

  /** How many poster candidates a card walks — the primary and up to five cinema fallbacks. */
  val MaxPosterCandidates = 6

  /** The first [[MaxPosterCandidates]] of `urls` in their order, except that the posters of a
   *  source that serves every film at any size ([[PosterRendition.resizable]]: TMDB, IMDb) always
   *  make the cut. They rank after every cinema's, so a film many cinemas list would otherwise
   *  lose them — and with them the one poster that reliably downloads. */
  def candidates(urls: Seq[String]): Seq[String] = {
    val all  = urls.filter(_.nonEmpty).distinct
    val sure = all.filter(PosterRendition.resizable).take(MaxPosterCandidates)
    val kept = (all.filterNot(sure.contains).take(MaxPosterCandidates - sure.size) ++ sure).toSet
    all.filter(kept)
  }
}
