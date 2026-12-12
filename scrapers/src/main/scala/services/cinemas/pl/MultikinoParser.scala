package services.cinemas.pl

import java.time.LocalDateTime

import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, ScraperParse, VueCinemasPlatformParser}
import services.titles.rules.TitleRuleKey
import services.titles.TitleNormalizer

/**
 * Pure JSON → `CinemaMovie` transformation for the Multikino API response.
 * No I/O: callers fetch the body (via `HttpFetch`) and hand it here. Keeping
 * parsing separate from transport lets the parsing be unit-tested against
 * recorded fixtures without any HTTP stubbing.
 */
object MultikinoParser {
  private val BaseUrl = "https://www.multikino.pl"

  /** `cinema` is the Multikino venue the response lists: each multi-city client passes its own. */
  def parse(json: String, cinema: Cinema, titles: TitleNormalizer): Seq[CinemaMovie] =
    (Json.parse(json) \ "result").as[JsArray].value.map(parseFilm(_, cinema, titles)).toSeq

  /** Strip cycle decoration so a decorated screening merges onto the same row
   *  — and enriches off the same clean title — as the regular run: "Kino na
   *  obcasach: X" (ladies' programme), "Kolekcja Mamoru Hosody: X" (anime
   *  retrospective). The underlying films are widely-released titles other
   *  cinemas list bare; leaving the prefix on produces a Multikino-only
   *  variant TMDB / Filmweb queries can't find. Public for direct unit tests. */
  // Cycle-decoration stripping now lives in the editable "multikino" rules (see
  // TitleRules); this delegates so it stays unit-testable here. The rules are
  // country-scoped, so the caller says whose they are.
  def cleanTitle(filmTitle: String, titles: TitleNormalizer): String =
    titles.cinemaClean(TitleRuleKey("multikino"), filmTitle)

  private def parseFilm(film: JsValue, cinema: Cinema, titles: TitleNormalizer): CinemaMovie = {
    val multikinoId = (film \ "filmId").asOpt[String].filter(_.nonEmpty)
    val mxcId       = (film \ "movieXchangeCode").asOpt[String].filter(_.nonEmpty)
    val sessions    = (film \ "showingGroups").asOpt[JsArray].map(_.value).getOrElse(Seq.empty)
                        .flatMap(g => (g \ "sessions").as[JsArray].value)
    CinemaMovie(
      movie       = movieOf(film, titles),
      cinema      = cinema,
      posterUrl   = (film \ "posterImageSrc").asOpt[String].filter(_.nonEmpty),
      filmUrl     = absoluteUrl((film \ "filmUrl").asOpt[String]),
      synopsis    = (film \ "synopsisShort").asOpt[String].filter(_.nonEmpty).map(tools.TextNormalization.stripHtml),
      cast        = names(film, "cast"),
      director    = names(film, "director"),
      showtimes   = sessions.flatMap(parseSession).toSeq,
      externalIds = (multikinoId.map("mk" -> _) ++ mxcId.map("mxc" -> _)).toMap,
      trailerUrl  = VueCinemasPlatformParser.youTubeTrailer(film),
      // Same Vue-platform `certificate = {name, description, src}` shape the UK
      // reads (see VueCinemasPlatformParser) — `name` is the Polish rating label
      // ("15+", "18+"). `normalizeDroppingNoRestriction` drops the "TBC"
      // placeholder, blanks, and the Polish "no restriction" marker "BO" (bez
      // ograniczeń, also "b.o.") — verbatim otherwise, so "15+"/"18+" stay as
      // spelled.
      ageRating   = AgeRating.normalizeDroppingNoRestriction((film \ "certificate" \ "name").asOpt[String])
    )
  }

  private def movieOf(film: JsValue, titles: TitleNormalizer): Movie = {
    val rawFilmTitle = (film \ "filmTitle").as[String]
    // Casing is applied centrally at the scrape choke point
    // (`TitleNormalizer.recase`), not here — the Multikino API ships ALL-CAPS.
    val title        = cleanTitle(rawFilmTitle, titles)
    Movie(
      title          = title,
      rawTitle       = Some(rawFilmTitle),
      runtimeMinutes = (film \ "runningTime").asOpt[Int],
      // `releaseDate` from Multikino's API is the Polish theatrical (re-)
      // release date, not the film's production year — e.g. "Zawieście
      // czerwone latarnie" (Raise the Red Lantern, 1991) comes back with
      // releaseDate=2026-06-18. Using that for `releaseYear` poisons TMDB
      // resolution: year-scoped search excludes the actual film, and the
      // year-less fallback picks whatever now shares the Polish title
      // (often a famous English-language film with the same translation).
      // We have no production-year field in this API, so leave it None
      // and let TMDB rank by title alone.
      releaseYear    = None,
      // ... but the Polish release can never precede the film, so its year bounds the film's from above
      // (a re-release names the film no later than that year).
      releaseYearUpperBound = (film \ "releaseDate").asOpt[String].flatMap(date => date.take(4).toIntOption),
      // English/international release title — non-empty on ~5% of films
      // (Cirque du Soleil, opera/concert documents, English-language imports
      // distributed under a Polish title). Empty on Polish releases and
      // most blockbusters where the Polish title IS the only known
      // identifier. Useful as a TMDB-search fallback for niche titles.
      originalTitle  = (film \ "originalTitle").asOpt[String].filter(_.nonEmpty),
      // Multikino's `genres` field is schema-present but empty across the
      // current Poznań catalog (`"genres": []`). Extract anyway so a future
      // upstream backfill flows through automatically — the merge layer
      // demotes Multikino under TMDB/Filmweb so an empty list here is
      // harmless when richer sources have data.
      genres         = ScraperParse.jsonNames(film \ "genres")
    )
  }

  private def names(film: JsValue, field: String): Seq[String] =
    (film \ field).asOpt[String].filter(_.nonEmpty).toSeq.flatMap(ScraperParse.commaItems)

  private def parseSession(session: JsValue): Option[Showtime] =
    (session \ "startTime").asOpt[String].map { startTime =>
      val attrs = (session \ "attributes").asOpt[JsArray].map(_.value).getOrElse(Seq.empty)
                    .flatMap(a => (a \ "name").asOpt[String]).toSet
      Showtime(
        dateTime   = LocalDateTime.parse(startTime),
        bookingUrl = absoluteUrl((session \ "bookingUrl").asOpt[String]),
        room       = (session \ "screenName").asOpt[String].filter(_.nonEmpty),
        format     = parseFormat(attrs)
      )
    }

  // Multikino tags Language attributes as DUBBING / NAPISY / JĘZYK ORYGINALNY.
  // Normalise to DUB / NAP tokens (other clients use the same); original-language
  // screenings get no language tag (matches Cinema City's behaviour).
  private def parseFormat(attrs: Set[String]): List[String] = List(
    attrs.find(n => n == "2D" || n == "3D"),
    if (attrs.contains("DUBBING"))     Some("DUB")
    else if (attrs.contains("NAPISY")) Some("NAP")
    else None
    // "Projektor laserowy" is deliberately NOT a badge (owner, 2026-12-12): every one of the fixture's 667 sessions
    // carries it, and a badge on all screenings tells a visitor nothing (Cinema City's LASER, ~37% of its sessions, does).
  ).flatten

  private def absoluteUrl(url: Option[String]): Option[String] =
    url.filter(_.nonEmpty).map(u => if (u.startsWith("http")) u else BaseUrl + u)
}
