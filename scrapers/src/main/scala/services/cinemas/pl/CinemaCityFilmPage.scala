package services.cinemas.pl

import java.util.Locale

import services.cinemas.common.{AgeRating, ScraperParse}
import tools.JsonText

/** Cinema City's public film page: the per-film details it embeds, read for the deferred `fetchFilmDetail`. */
object CinemaCityFilmPage {

  /** Per-film metadata parsed from the public film page. Countries used to
   *  live in a `<p>Produkcja: …</p>` line; cast/director/synopsis come from
   *  the page's embedded `var filmDetails = {…}` JSON blob, which carries
   *  the same shape the in-page React component renders from. */
  case class Details(
    synopsis:   Option[String],
    cast:       Seq[String],
    director:   Seq[String],
    countries:  Seq[String],
    genres:     Seq[String],
    trailerUrl: Option[String],
    ageRating:  Option[String]
  )

  object Details {
    val empty: Details = Details(None, Seq.empty, Seq.empty, Seq.empty, Seq.empty, None, None)
  }

  // Embedded JS object: `var filmDetails = { ... };`. Single-line, JSON-valued.
  // The `(?s)` flag lets `.*?` span newlines if a future page wraps the
  // value; today it's a single line.
  private val FilmDetailsRe = """(?s)var\s+filmDetails\s*=\s*(\{.*?\})\s*;""".r

  // Fallback production-country line — `var filmDetails.releaseCountry` is
  // a single string ("USA"), while the page also renders a longer
  // `<p>Produkcja: Belgia, Francja, USA 2026</p>` line that's more reliable
  // for co-productions. We prefer that line; if it's missing we fall back
  // to `releaseCountry`.
  private val ProductionLineRe = """<p>Produkcja:\s*([^<]+?)\s*</p>""".r
  private val TrailingYearRe   = """\s+\d{4}\s*$""".r

  /** Parse the film-details page. Public for the spec. */
  def parseDetails(html: String): Details = {
    val js        = FilmDetailsRe.findFirstMatchIn(html).flatMap(m => JsonText.decoded[CinemaCityWire.FilmDetailsBlob](m.group(1).nn)) // `.nn`: the group is mandatory
    val castRaw   = js.flatMap(_.cast).filter(_.nonEmpty)
    val cast      = castRaw.map(s => tools.TextNormalization.dropTrailingPartialNameIfLong(s))
                      .toSeq.flatMap(ScraperParse.commaItems)
    val director  = js.flatMap(_.directors).filter(_.nonEmpty)
                      .toSeq.flatMap(ScraperParse.commaItems)
    val synopsis  = js.flatMap(_.synopsis).filter(_.nonEmpty)
      .map(tools.TextNormalization.stripHtml)
    val countries = parseCountries(html)
      .orElse(js.flatMap(_.releaseCountry).filter(_.nonEmpty)
        .map(ScraperParse.commaItems))
      .getOrElse(Seq.empty)
    // `filmDetails.categoriesAttributes` is a list of English lowercase
    // genre tokens (`"comedy"`, `"drama"`, `"sci-fi"`). Map the common
    // ones onto the Polish labels TMDB/Filmweb use so all three sources
    // converge on the same spelling; unknown tokens get the empty list
    // (skip rather than guess at translation).
    val genres = js.flatMap(_.categoriesAttributes).getOrElse(Seq.empty)
      .filter(_.nonEmpty)
      .flatMap(token => CategoryToPolish.get(token.toLowerCase(Locale.ROOT)))
      .distinct
    // Trailer: `filmDetails.videoLink` is a single YouTube watch URL when the
    // film has a trailer. `mediaList[].url` for `type=="Video"` is the same
    // URL surfaced under the media-gallery shape; we read it as a fallback
    // for films where `videoLink` is empty but a Video entry exists.
    val videoLink = js.flatMap(_.videoLink).filter(_.nonEmpty)
    val mediaVideo = js.flatMap(_.mediaList).flatMap(_
      .find(_.`type`.contains("Video"))
      .flatMap(_.url)
      .filter(_.nonEmpty))
    val trailerUrl = videoLink.orElse(mediaVideo)
      .flatMap(ScraperParse.youTubeWatchUrl)
    // Polish age rating from `filmDetails.ageRestrictionName`: "na" means no
    // restriction (drop it — an unrated film stays unbadged), while "12-plus"
    // etc. carry the numeric core with a "-plus" suffix we strip to the bare
    // "12" before the shared `AgeRating.normalize` trims/placeholder-filters.
    val ageRating = js.flatMap(_.ageRestrictionName)
      .filterNot(_.equalsIgnoreCase("na"))
      .flatMap(name => AgeRating.normalize(name.stripSuffix("-plus")))
    Details(synopsis = synopsis, cast = cast, director = director, countries = countries, genres = genres, trailerUrl = trailerUrl, ageRating = ageRating)
  }

  /** Cinema City's `categoriesAttributes` tokens → the Polish labels TMDB
   *  and Filmweb use. Covers the common cases; unknown tokens drop rather
   *  than getting passed through verbatim (English in a Polish-language UI
   *  would look like a bug). Extend as new tokens appear on production
   *  films — `WriteCinemaCity` re-records the fixture against live data. */
  private val CategoryToPolish: Map[String, String] = Map(
    "action"      -> "Akcja",
    "adventure"   -> "Przygodowy",
    "animation"   -> "Animacja",
    "anime"       -> "Anime",
    "biography"   -> "Biograficzny",
    "comedy"      -> "Komedia",
    "concert"     -> "Koncert",
    "crime"       -> "Kryminał",
    "documentary" -> "Dokumentalny",
    "drama"       -> "Dramat",
    "family"      -> "Familijny",
    "fantasy"     -> "Fantasy",
    "history"     -> "Historyczny",
    "horror"      -> "Horror",
    "musical"     -> "Musical",
    "music"       -> "Muzyczny",
    "mystery"     -> "Tajemnica",
    "opera"       -> "Opera",
    "romance"     -> "Romans",
    "sci-fi"      -> "Sci-Fi",
    "scifi"       -> "Sci-Fi",
    "sport"       -> "Sportowy",
    "thriller"    -> "Thriller",
    "war"         -> "Wojenny",
    "western"     -> "Western"
  )

  /** Extract production-country list from the `<p>Produkcja: …</p>` line.
   *  Returns None when the line is absent so the caller can decide whether
   *  to fall back to `filmDetails.releaseCountry`. */
  private[cinemas] def parseCountries(html: String): Option[Seq[String]] =
    ProductionLineRe.findFirstMatchIn(html).map { m =>
      TrailingYearRe.replaceFirstIn(m.group(1).nn, "").trim // `.nn`: the group is mandatory
    }.filter(_.nonEmpty).map(ScraperParse.commaItems)
}
