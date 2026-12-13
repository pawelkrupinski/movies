package clients

import models.{ImdbId, TmdbId, TmdbPersonId, WikidataId}
import java.util.Locale

import play.api.libs.json.*

/**
 * How each TMDB response body is read: ONE parser per response, shared by [[TmdbClient]]'s own
 * calls and by the normalized identity store (`services.tmdb.TmdbStore`), so a stored answer is
 * by construction what the client would have made of the body. Pure — no HTTP, no key.
 */
object TmdbResponses {
  import TmdbWire.*

  /** A title search's results, most popular first. */
  def popularFirst(body: String): Seq[TmdbClient.SearchResult] =
    rankedResults(body).sortBy(-_.popularity)

  /** A title search's results in TMDB's OWN order. */
  def rankedResults(body: String): Seq[TmdbClient.SearchResult] =
    Json.parse(body).as[Page[FilmRow]].results.flatMap(searchResult(_, withOverview = true))

  /** A person search's people, those TMDB knows for directing first, in its order otherwise. */
  def personCandidates(body: String): Seq[TmdbPersonId] = {
    val (directing, others) = Json.parse(body).as[Page[IdRow]].results.partition(_.knownForDepartment.contains("Directing"))
    (directing ++ others).flatMap(_.id.map(TmdbPersonId(_))).distinct
  }

  /** A change list's page: the films (or people) TMDB edited in the window, and how many pages it has. */
  def changedIds(body: String): (Seq[TmdbId], Int) = {
    val page = Json.parse(body).as[Page[IdRow]]
    (page.results.flatMap(_.id.map(TmdbId(_))), page.totalPages.getOrElse(1))
  }

  /** One film's edits in the window, a [[TmdbClient.MovieEdit]] per changed key. */
  def movieEdits(body: String): Seq[TmdbClient.MovieEdit] =
    Json.parse(body).as[Changes].changes.flatMap { change =>
      change.key.map { key =>
        val values = change.items.flatMap(i => Seq(i.value, i.originalValue).flatten)
        TmdbClient.MovieEdit(key, change.items.flatMap(_.language).filter(_.nonEmpty).toSet,
          values.flatMap(_.job).toSet,
          values.flatMap(v => v.personId.map(TmdbPersonId(_)).zip(v.department)).distinct)
      }
    }

  /** A person's films credited in `department` (crew), once each, in TMDB's order. */
  def creditsIn(body: String, department: String): Seq[TmdbClient.SearchResult] =
    Json.parse(body).as[PersonCredits].crew
      .filter(_.department.contains(department))
      .flatMap(c => searchResult(c.film, withOverview = false))
      .distinctBy(_.id)

  /** A find-by-external-id's films, most popular first. */
  def findMovieResults(body: String): Seq[TmdbClient.SearchResult] =
    Json.parse(body).as[Find].movieResults.flatMap(searchResult(_, withOverview = true)).sortBy(-_.popularity)

  /** One film row of a search, a find or a person's credits — those carry no overview. */
  private def searchResult(row: FilmRow, withOverview: Boolean): Option[TmdbClient.SearchResult] =
    row.id.map(TmdbId(_)).map { id =>
      TmdbClient.SearchResult(
        id            = id,
        title         = row.title.getOrElse(""),
        originalTitle = row.originalTitle,
        releaseYear   = TmdbJson.releaseYear(row.releaseDate),
        popularity    = row.popularity.getOrElse(0.0),
        overview      = if (withOverview) row.overview.filter(_.nonEmpty) else None
      )
    }

  /** Every person id credited anywhere on a movie's `/credits` crew. */
  def crewPersonIds(body: String): Set[TmdbPersonId] =
    Json.parse(body).as[MovieCredits].crew.flatMap(_.id.map(TmdbPersonId(_))).toSet

  /** The Director-job names of a movie's `/credits`, both the localised and the native-script one. */
  def directorNames(body: String): Set[String] =
    Json.parse(body).as[MovieCredits].crew
      .filter(_.job.exists(TmdbJson.Director.contains))
      .flatMap(c => Seq(c.name, c.originalName).flatten)
      .filter(_.nonEmpty)
      .toSet

  /** A movie's `/external_ids`: the IMDb and Wikidata ids it carries, each only when it has its id's prefix. */
  def externalIds(body: String): TmdbClient.ExternalIds = {
    val wire = Json.parse(body).as[ExternalIds]
    TmdbClient.ExternalIds(
      imdbId     = wire.imdbId.filter(_.startsWith("tt")).map(ImdbId(_)),
      wikidataId = wire.wikidataId.filter(_.startsWith("Q")).map(WikidataId(_)))
  }

  /** A movie's production-language original title, from `/movie/{id}` asked without a language. */
  def originalTitle(body: String): Option[String] =
    Json.parse(body).as[Movie].originalTitle.filter(_.nonEmpty)

  /** The `certification` for `country` (ISO-3166-1, e.g. "GB"/"DE"/"PL") from a
   *  release-dates block: the matching `results[].iso_3166_1` entry's first non-blank
   *  `release_dates[].certification`, verbatim. None when the country isn't listed or
   *  carries only blank certs. Pure (no I/O) so the country-selection is unit-tested
   *  without a live call.
   *
   *  Takes the BLOCK, not the whole response, so it reads the same either way: TMDB's
   *  `/movie/{id}/release_dates` body and the `release_dates` value appended to a detail
   *  response are the same `{id, results[]}` shape. */
  def certificationFor(js: JsValue, country: String): Option[String] =
    certificationIn(js.as[ReleaseDates], country)

  private def certificationIn(block: ReleaseDates, country: String): Option[String] =
    block.results
      .find(_.country.contains(country))
      .flatMap(_.releaseDates.flatMap(_.certification).map(_.trim).find(_.nonEmpty))

  /** `/movie/{id}?language=en-US&append_to_response=alternative_titles` → the English title, year
   *  and US release title the ratings resolve their URLs by. */
  def details(js: JsValue): TmdbClient.Details = {
    val movie = js.as[Movie]
    // Prefer the "untyped" US alt-title (an actual release title) over
    // ones tagged as "alternative spelling" / "working title" / "informal".
    val usAltTitles = movie.alternativeTitles.toSeq.flatMap(_.titles).filter(_.country.contains("US"))
    val usTitle = usAltTitles
      .find(_.kind.forall(_.isEmpty))
      .orElse(usAltTitles.headOption)
      .flatMap(_.title.filter(_.nonEmpty))
    TmdbClient.Details(
      englishTitle = movie.title.filter(_.nonEmpty),
      releaseYear  = TmdbJson.releaseYear(movie.releaseDate),
      usTitle      = usTitle
    )
  }

  /** `/movie/{id}?language=<deployment>&append_to_response=credits,release_dates` → the Tmdb slot's
   *  fields, in `language`. `poster` is the best portrait poster `/images` offered, if any; without one
   *  the record's own `poster_path` stands. */
  def fullDetails(js: JsValue, language: Locale, poster: Option[String]): TmdbClient.FullDetails = {
    val movie = js.as[Movie]
    val credits = movie.credits.getOrElse(MovieCredits(Nil, Nil))
    val directors = credits.crew.filter(_.job.exists(TmdbJson.Director.contains)).flatMap(_.name).filter(_.nonEmpty)
    // Writers too: a venue prints the writer as often as the director ("Drzewo
    // magii" is directed by Ben Gregor and written by Simon Farnaby), and the
    // verdict on a candidate asks whether the credited name is on the CREW.
    val writers = credits.crew
      .filter(_.job.exists(TmdbClient.WritingJobs.contains))
      .flatMap(_.name).filter(_.nonEmpty).distinct
    val topCast = credits.cast
      .sortBy(_.order.getOrElse(Int.MaxValue))
      .flatMap(_.name).filter(_.nonEmpty)
      .take(MaxCastNames)
    val countries = movie.productionCountries.flatMap(_.name).filter(_.nonEmpty)
    // Deployment-language genre names. TMDB returns the `genres` field
    // pre-localised in the requested language ("Dramat"/"Drama") —
    // no separate id→name lookup needed.
    val genres = movie.genres.flatMap(_.name).filter(_.nonEmpty)
      .map(models.GenreNames.canonical(_, language)).distinct
    // Per-country age rating (BBFC "12A", FSK "16", …) out of the APPENDED
    // `release_dates` block, selecting the DEPLOYMENT country's certification. A
    // cinema-scraped rating still wins (`MovieRecord.ageRating` is cinema-first);
    // this is the fallback that gives every resolved film a per-country rating even
    // where no cinema exposes one — in Poland that is every arthouse and independent
    // venue, since only the three big chains label a certificate. Best-effort: a
    // body without the block yields None. Verbatim — TMDB's own label for that country.
    val ageRating = Option(language.getCountry).filter(_.nonEmpty).flatMap(country =>
      movie.releaseDates.flatMap(certificationIn(_, country)))
    TmdbClient.FullDetails(
      title         = movie.title.filter(_.nonEmpty),
      originalTitle = movie.originalTitle.filter(_.nonEmpty),
      synopsis      = movie.overview.filter(_.nonEmpty),
      director      = directors,
      writers       = writers,
      cast          = topCast,
      runtimeMinutes= movie.runtime.filter(_ > 0),
      releaseYear   = TmdbJson.releaseYear(movie.releaseDate),
      countries     = countries,
      genres        = genres,
      posterUrl     = poster.orElse(movie.posterPath.filter(_.nonEmpty).map(p => s"${TmdbClient.PosterBase}$p")),
      ageRating     = ageRating
    )
  }

  // Top-N cast cap for `fullDetails.cast`. TMDB's `cast` is the whole role
  // list; keeping the top 5 matches the length cinemas typically ship.
  private val MaxCastNames = 5

  /** `/movie/{id}/images` → its poster variants, each with its language, shape and votes. */
  def posters(body: String): Seq[TmdbClient.PosterImage] =
    Json.parse(body).as[Images].posters.flatMap { row =>
      row.filePath.filter(_.nonEmpty).map { fp =>
        TmdbClient.PosterImage(
          filePath    = fp,
          language    = row.language.filter(_.nonEmpty),
          aspectRatio = row.aspectRatio.getOrElse(0.0),
          voteAverage = row.voteAverage.getOrElse(0.0),
          width       = row.width.getOrElse(0),
          voteCount   = row.voteCount.getOrElse(0)
        )
      }
    }

  /** Pick the best *portrait* poster URL from a `/images` poster set,
   *  preferring artwork tagged with the DEPLOYMENT's language. Drops
   *  landscape/square variants (aspect ratio above `TmdbClient.MaxPortraitAspectRatio`),
   *  then orders by (own language first, highest community vote, then
   *  resolution) and returns the winner as a w500 CDN URL. None when nothing
   *  portrait survives — the caller falls back to `poster_path`.
   *
   *  `language` is the bare subtag ("pl", "de", "en") matching `/images`'
   *  `iso_639_1`. It used to be hardcoded "pl", which was inert only as long as
   *  `posters` was already scoped to `<lang>,null`: any set that also carried
   *  Polish artwork (a widened `include_image_language`, a default-language
   *  client in a spec) handed a German deployment the Polish poster. */
  def bestPortraitPosterUrl(posters: Seq[TmdbClient.PosterImage], language: String): Option[String] =
    posters
      .filter(p => p.aspectRatio > 0 && p.aspectRatio <= TmdbClient.MaxPortraitAspectRatio)
      .sortBy(p => (if (p.language.contains(language)) 0 else 1, -p.voteAverage, -p.width))
      .headOption
      .map(p => s"${TmdbClient.PosterBase}${p.filePath}")
}
