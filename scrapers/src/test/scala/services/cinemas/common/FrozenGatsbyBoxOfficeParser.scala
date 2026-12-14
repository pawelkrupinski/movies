package services.cinemas.common

// The hand-lookup parser GatsbyBoxOfficeParser replaced, frozen for the equivalence proof; deleted once it has run.

import java.util.Locale

import models.TrailerEmbed
import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText

/**
 * Pure JSON → `CinemaMovie` transformation for the Webedia "box office" Gatsby
 * platform (see [[GatsbyBoxOfficeClient]] for the endpoints and why one client
 * serves both UK brands). No I/O: the client fetches the two bodies and hands
 * them here, so every parsing rule below is unit-testable against recorded
 * fixtures with no HTTP stubbing.
 *
 * The join this file exists to do: the schedule endpoint keys screenings by a
 * bare numeric `movieId` and carries NO film metadata at all — not even a
 * title. The chain-wide Gatsby static query (`allMovie`) is the only place that
 * id resolves to a title/poster/genres, so `parse` takes both bodies and joins
 * them. A scheduled id absent from the catalogue is DROPPED: a film we can only
 * name "1000048157" is unenrichable and unshowable, so a row for it would be
 * worse than no row. (Verified 2026-07-27: the catalogue covered 65/65 of
 * Bluewater's scheduled ids, so the drop is a guard, not a routine path.)
 */
object FrozenGatsbyBoxOfficeParser {

  /** The catalogue fields the platform's Gatsby query actually selects. The
   *  schema also declares `runtime`, `release`, `synopsis`, `direction`,
   *  `casting` and `certificate`, but those are `null` for EVERY node on both
   *  UK brands (verified 2026-07-27: 113/113 Showcase and 137/137 Everyman) —
   *  the site's static query simply doesn't populate them. The film page loads
   *  them client-side from `movies?ids=` instead, which [[parseDetails]] reads:
   *  a venue's own credit and running time are what tell remade titles apart
   *  ("Dracula (4K Restoration)" is Terence Fisher's 1958 film, 93 minutes). */
  case class CatalogueFilm(
    title:         String,
    originalTitle: Option[String],
    posterUrl:     Option[String],
    path:          Option[String],
    genres:        Seq[String],
    trailerUrl:    Option[String]
  )

  /** The venue a response is read for. `theaterId` selects its branch of the schedule response (the endpoint takes a
   *  list of theatres and keys the reply by id, even though we only ever ask for one). `baseUrl` turns the catalogue's
   *  site-relative `path` into the absolute film-page URL. `ageRatings` are the certificates the brand's rating system
   *  speaks: BBFC for the UK brands, MPA for the US. */
  final case class Venue(theaterId: BoxOfficeTheaterId, cinema: Cinema, baseUrl: String, market: Market = Market.Uk)

  /** What a brand's market reads off the platform's answers: the certificates its `certificate` field can hold, and what its
   *  `release` date is. */
  final case class Market(ageRatings: Set[String], release: BrandRelease)
  object Market {
    val Uk: Market = Market(BbfcCertificates, BrandRelease.Ignored)
    val Us: Market = Market(MpaCertificates, BrandRelease.UpperBound)
  }

  /** What a brand's `release` date is made of. It is the brand's own release date (a re-release's too: 2026-10-16 for Hammer's 1958
   *  "Dracula (4K Restoration)"), never a production year, so where a market reads it, it bounds the year from above and never
   *  states it. `Ignored` leaves it unread (the UK brands, whose scrape decisions are not this one's). */
  enum BrandRelease { case Ignored, UpperBound }

  /** Join the venue's schedule against the chain's film catalogue. */
  def parse(scheduleJson: String, catalogueJson: String, venue: Venue, details: Map[SiteFilmId, FilmDetails] = Map.empty): Seq[CinemaMovie] = {
    val catalogue = parseCatalogue(catalogueJson)
    scheduleOf(scheduleJson, venue.theaterId).flatMap { case (movieId, byDate) =>
      val showtimes = parseShowtimes(byDate)
      catalogue.get(movieId)
        .filter(_ => showtimes.nonEmpty)
        .map(film => toCinemaMovie(movieId, film, showtimes, venue, details.get(movieId)))
    }.sortBy(_.movie.title)
  }

  // A body that is not JSON throws: a failed read, never an empty programme.
  private def scheduleOf(scheduleJson: String, theaterId: BoxOfficeTheaterId): Seq[(SiteFilmId, JsValue)] =
    (Json.parse(scheduleJson) \ theaterId.value \ "schedule")
      .asOpt[JsObject].map(_.fields.toSeq.map { case (id, byDate) => SiteFilmId(id) -> byDate }).getOrElse(Seq.empty)

  /** The film ids a venue's schedule lists: what the details request asks about. */
  def scheduledMovieIds(scheduleJson: String, theaterId: BoxOfficeTheaterId): Seq[SiteFilmId] = scheduleOf(scheduleJson, theaterId).map(_._1)

  /** What the platform's `movies?ids=` endpoint knows of a film and its static catalogue query does
   *  not select: the credits and running time the site renders client-side. `release` is the brand's
   *  RELEASE date — 2026-10-16 for Hammer's 1958 "Dracula (4K Restoration)" — never a production
   *  year: `releaseYear` is its year, for a venue whose [[BrandRelease]] reads it as an upper bound. */
  final case class FilmDetails(directors: Seq[String], runtimeMinutes: Option[Int], cast: Seq[String], synopsis: Option[String],
                               certificate: Option[String] = None, releaseYear: Option[Int] = None)

  /** The certificates a UK brand's `certificate` field can legitimately hold (BBFC). Whitelisted,
   *  not passed through, so a vendor value we don't recognise (a rating-pending placeholder, a
   *  foreign certificate on an import) drops instead of reaching a card. */
  val BbfcCertificates: Set[String] = services.titles.BbfcCertificate.Public.toSet
  /** The same for the US brands on the platform (MPA ratings). */
  val MpaCertificates: Set[String] = Set("G", "PG", "PG-13", "R", "NC-17")

  /** `movies?ids=…`: a JSON array of films keyed by the catalogue's id. Directors and co-directors are
   *  both credited as directors; `runtime` is in seconds. */
  def parseDetails(json: String): Map[SiteFilmId, FilmDetails] =
    ScraperParse.json(json).flatMap(_.asOpt[Seq[JsValue]]).getOrElse(Nil).flatMap { n =>
      jsonText(n \ "id").map(id => SiteFilmId(id) -> detailsOf(n))
    }.toMap

  /** One film node of a `movies?ids=` response: `direction` and `coDirection` are separate arrays
   *  on the wire but one director list here; `runtime` is seconds, read as whole minutes. The
   *  ONE reading of that shape — Cineworld's deferred detail reads its film through it too. */
  def detailsOf(n: JsValue): FilmDetails = {
    def names(field: String) = (n \ field).asOpt[Seq[String]].getOrElse(Nil).map(_.trim).filter(_.nonEmpty)
    FilmDetails(
      directors      = (names("direction") ++ names("coDirection")).distinct,
      runtimeMinutes = (n \ "runtime").asOpt[Int].filter(_ > 0).map(_ / 60),
      cast           = names("casting"),
      synopsis       = jsonText(n \ "synopsis"),
      certificate    = (n \ "certificate").asOpt[String].map(_.trim.toUpperCase(Locale.ROOT)).filter(_.nonEmpty),
      releaseYear    = ScraperParse.premiereYear((n \ "release").asOpt[String]))
  }

  /** `data.allMovie.nodes[]` keyed by the same numeric id the schedule uses.
   *  Pure + public so a spec can assert the catalogue independently of any
   *  schedule. */
  def parseCatalogue(json: String): Map[SiteFilmId, CatalogueFilm] =
    // Not JSON, or JSON without the node list (a GraphQL error answer), throws: with
    // no catalogue every scheduled film would drop and the venue read empty.
    (Json.parse(json) \ "data" \ "allMovie" \ "nodes").asOpt[Seq[JsValue]]
      .getOrElse(throw new IllegalStateException(s"the catalogue answer has no data.allMovie.nodes: ${json.take(200)}"))
      .flatMap { n =>
        for {
          id    <- jsonText(n \ "id")
          title <- jsonText(n \ "title").map(closeDanglingParenthesis)
        } yield SiteFilmId(id) -> CatalogueFilm(
          title = title,
          // Both brands echo the same string here for English-language films;
          // carry it only when it genuinely differs, matching the Webedia
          // sibling's rule so a TMDB search doesn't get a duplicate hint.
          originalTitle = (n \ "originalTitle").asOpt[String].map(_.trim)
            .filter(_.nonEmpty).filter(_ != title),
          posterUrl  = jsonText(n \ "poster"),
          path       = jsonText(n \ "path"),
          genres     = parseGenres((n \ "genres").asOpt[String]),
          // `trailer.youtube` is an ARRAY of watch URLs (populated on ~70% of
          // nodes); `HD`/`SD` sit alongside it and are always null here. Commit
          // only when the first entry parses as an embeddable YouTube id, as
          // MultikinoParser does.
          trailerUrl = (n \ "trailer" \ "youtube").asOpt[Seq[String]].getOrElse(Nil)
            .headOption.flatMap(TrailerEmbed.youTubeId)
            .map(id => s"https://www.youtube.com/watch?v=$id")
        )
      }.toMap

  /** "Throwback: Casino Royale (20th Anniversary" → "…(20th Anniversary)". The CMS `title` loses a
   *  closing parenthesis now and then (Everyman's 1000051611, 2026-09-27, whose `originalTitle` still
   *  has it); a trailing group opened and never closed is closed, so the card and the enrichment
   *  query don't carry a dangling "(". Anything else unbalanced is left as billed. */
  private def closeDanglingParenthesis(title: String): String =
    if (title.count(_ == '(') == title.count(_ == ')') + 1 && title.lastIndexOf('(') > title.lastIndexOf(')')) s"$title)"
    else title

  /** "ADVENTURE, SCIENCE_FICTION" → List("Adventure", "Science fiction"). The
   *  platform ships a comma-separated SCREAMING_SNAKE enum; leave it verbatim
   *  and the genre chips read as shouting placeholders. */
  private def parseGenres(raw: Option[String]): Seq[String] =
    raw.getOrElse("").split(",").toSeq
      .map(_.trim.replace('_', ' ').toLowerCase(Locale.ROOT))
      .filter(_.nonEmpty)
      .map(g => g.substring(0, 1).toUpperCase(Locale.ROOT) + g.substring(1))
      .distinct

  /** One film's `{date: [session, …]}` block flattened into screenings.
   *
   *  `isExpired` sessions are dropped — the platform keeps a day's already-
   *  started screenings in the payload with the flag set, and a booking link
   *  that no longer sells. Deduped by (time, booking) because the same
   *  screening can repeat across the tag-suffixed session ids, and time-ordered
   *  so the row is stable between scrapes. */
  private def parseShowtimes(byDate: JsValue): Seq[Showtime] =
    byDate.asOpt[JsObject].map(_.fields.toSeq.map { case (id, byDate) => SiteFilmId(id) -> byDate }).getOrElse(Seq.empty)
      .sortBy(_._1)
      .flatMap { case (_, sessions) =>
        sessions.asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(parseSession)
      }
      .distinctBy(s => (s.dateTime, s.bookingUrl))
      .sortBy(_.dateTime)

  private def parseSession(session: JsValue): Option[Showtime] =
    if ((session \ "isExpired").asOpt[Boolean].getOrElse(false)) None
    else
      // `startsAt` is the venue's wall-clock with no zone offset — the theatre's
      // own timeZone is what we passed into the query, so it parses straight to
      // a LocalDateTime.
      (session \ "startsAt").asOpt[String].flatMap(s => ScraperParse.isoDateTime(s.trim))
        .map { dateTime =>
          val tags = (session \ "tags").asOpt[Seq[String]].getOrElse(Nil)
          Showtime(
            dateTime   = dateTime,
            bookingUrl = FrozenWebediaBoxOffice.bookingUrl(session),
            room       = jsonText(session \ "screen" \ "name"),
            format     = formatTokens(tags)
          )
        }

  /** Screening tokens for one session's dotted `tags[]`.
   *
   *  Dimension first (so a row reads "2D"/"3D" the way Multikino's and Cinema
   *  City's do), then the vendor-shared premium-format tokens, then the
   *  language version, then the spoken-language marker. A plain digital
   *  screening yields just "2D".
   *
   *  Language lives here rather than in [[WebediaBoxOffice]] because the token
   *  is per-market: Germany wants OmU/OV, the UK wants SUB/DUB.
   *
   *  Public so a spec can pin a tag combination the live snapshot doesn't hold. */
  def formatTokens(tags: Seq[String]): List[String] = {
    val lower = tags.map(_.toLowerCase(Locale.ROOT))
    def has(needle: String) = lower.exists(_.contains(needle))

    // Both brands tag stereoscopic screenings twice — the projection format
    // (`Format.Projection.3d`) and the auditorium system (RealD3D). Either
    // alone means 3D; `Format.Projection.Digital` is the flat default.
    val dimension =
      if (has("format.projection.3d") || has("auditorium.experience.reald3d")) List("3D")
      else if (has("format.projection.digital"))                               List("2D")
      else                                                                     Nil

    // Subtitled and open caption both put the dialogue on the screen. Closed
    // caption does not: Showcase US tags nearly every session with it, beside
    // AudioDescription — the caption and audio-description DEVICES the venue
    // lends — so like those accessibility-only tags (audio description,
    // sensory-friendly) it is not a screening FORMAT and stays out of this list.
    val language =
      if (has("accessibility.subtitled") || has("accessibility.opencaption")) List("SUB")
      else if (has("accessibility.dubbed") || has("localization.dubbed")) List("DUB")
      else Nil

    // Foreign-language screenings carry the film's spoken language as a dotted
    // `Localization.Language.<Lang>` tag (Tamil, Telugu, Punjabi, Japanese …).
    // Surface the bare language name, uppercased to match every token above, so
    // a Tamil showing reads apart from the English default. This is WHAT the
    // dialogue is in, distinct from the SUB/DUB above (HOW it reaches you).
    val sourceLanguage = tags.collect {
      case tag if tag.toLowerCase(Locale.ROOT).startsWith("localization.language.") =>
        tag.substring(tag.lastIndexOf('.') + 1).toUpperCase(Locale.ROOT)
    }

    (dimension ++ FrozenWebediaBoxOffice.premiumTokens(tags) ++ language ++ sourceLanguage).distinct
  }

  private def toCinemaMovie(
    movieId:   SiteFilmId,
    film:      CatalogueFilm,
    showtimes: Seq[Showtime],
    venue:     Venue,
    details:   Option[FilmDetails]
  ): CinemaMovie = {
    val Venue(_, cinema, baseUrl, Market(ageRatings, release)) = venue
    CinemaMovie(
      movie = Movie(
        title          = film.title,
        runtimeMinutes = details.flatMap(_.runtimeMinutes),
        genres         = film.genres,
        originalTitle  = film.originalTitle,
        releaseYearUpperBound = release match {
          case BrandRelease.UpperBound => details.flatMap(_.releaseYear)
          case BrandRelease.Ignored    => None
        }
      ),
      cinema      = cinema,
      posterUrl   = film.posterUrl,
      filmUrl     = film.path.map(p => s"$baseUrl$p"),
      // The static catalogue query populates none of these; the details request does.
      synopsis    = details.flatMap(_.synopsis),
      cast        = details.fold(Seq.empty[String])(_.cast),
      director    = details.fold(Seq.empty[String])(_.directors),
      ageRating   = details.flatMap(_.certificate).filter(ageRatings),
      showtimes   = showtimes,
      // The platform's own film id — stable across venues within a brand, so a
      // merge can recognise the same film at two Showcase venues.
      externalIds = Map("boxoffice" -> movieId.value),
      trailerUrl  = film.trailerUrl
    )
  }
}

/**
 * The parts of Webedia's box-office response shape that are the SAME wherever
 * the vendor's platform is deployed — the `data.ticketing[]` booking-link block
 * and the `Format.Projection.*` / `Auditorium.Experience.*` tag namespace.
 *
 * These are shared because the repo already reaches this vendor three times: the
 * Gatsby "box office" sites here (Showcase / Everyman / Cineworld, UK) and the
 * classic website-JSON sites behind
 * [[services.cinemas.common.WebediaShowtimesClient]] (Filmstarts, DE). All serve
 * the identical `ticketing[].urls[]` shape with the identical `relay.mvtx.us`
 * trailing-junk quirk, and all tag screenings from the identical dotted
 * vocabulary.
 *
 * `WebediaShowtimesClient` shares [[cleanBookingUrl]]; it still reads its own
 * booking link (first provider's URL, no `default` preference) and its own tag
 * table, whose German/Spanish vocabulary differs from the UK brands'.
 */
object FrozenWebediaBoxOffice {

  /** The booking deep-link for one screening, off its `data.ticketing[]`.
   *
   *  Prefer the `default` provider: it is the brand's own clean ticketing URL
   *  (`purchase.everymancinema.com/launch/ticketing/<uuid>`). The `relay`
   *  provider is a `relay.mvtx.us` redirector whose `code=` parameter carries
   *  unencoded spaces and semicolons ("…&code=Gallery; Recliner; ReservedSeating"),
   *  so it only serves as the fallback — and gets cleaned either way. */
  def bookingUrl(session: JsValue): Option[String] = {
    val providers = (session \ "data" \ "ticketing").asOpt[Seq[JsValue]].getOrElse(Nil)
    def urlsOf(p: JsValue) = (p \ "urls").asOpt[Seq[String]].getOrElse(Nil)
    val preferred = providers.find(p => (p \ "provider").asOpt[String].contains("default"))
    preferred.toSeq.flatMap(urlsOf).headOption
      .orElse(providers.flatMap(urlsOf).headOption)
      .map(cleanBookingUrl)
      .filter(_.nonEmpty)
  }

  /** Relay booking URLs arrive with a render/attribute marker glued on past a
   *  space ("…&code=2D; SSR", "…&code=Gallery; Recliner"); take the URL up to
   *  the first whitespace and drop a stray trailing ";". */
  def cleanBookingUrl(url: String): String =
    url.trim.split("\\s+").headOption.getOrElse(url).stripSuffix(";")

  /** Premium/projection tokens from the vendor's dotted tag vocabulary, minus
   *  the plain-digital and stereoscopic tags (which every deployment folds into
   *  its own dimension token) and minus anything market-specific.
   *
   *  Confirmed present on the UK brands 2026-07-27 (`Format.Projection.Laser`,
   *  `Auditorium.Experience.PLF` at Showcase; `Format.Projection.35mm`,
   *  `Auditorium.Experience.DolbyAtmos` at Everyman; `Format.Projection.HFR` in
   *  both vocabularies). `Format.Projection.Imax` is in the vendor's shared
   *  797-entry taxonomy and is already mapped by the German sibling, so it is
   *  carried here too even though neither UK brand runs an IMAX screen.
   *
   *  `4dx`/`screenx`/`infinityvision`/`4k` added 2026-09-18 off Cineworld's live
   *  schedule (its relaunched site runs this same platform — see
   *  [[services.cinemas.uk.CineworldClient]]): screens neither Showcase nor
   *  Everyman has, so their fixtures never exercised these tokens, but they're
   *  in the same shared `Auditorium.Experience.*`/`Format.Projection.*`
   *  namespace and cost both siblings nothing to recognise too. */
  def premiumTokens(tags: Seq[String]): List[String] = {
    val lower = tags.map(_.toLowerCase(Locale.ROOT))
    List(
      "format.projection.imax"               -> "IMAX",
      "auditorium.experience.4dx"            -> "4DX",
      "auditorium.experience.screenx"        -> "SCREENX",
      "auditorium.experience.infinityvision" -> "INFINITY",
      "format.projection.laser"              -> "LASER",
      "format.projection.hfr"                -> "HFR",
      "format.projection.4k"                 -> "4K",
      "format.projection.35mm"               -> "35MM",
      "auditorium.experience.plf"            -> "PLF",
      "auditorium.experience.dolbyatmos"     -> "ATMOS"
    ).collect { case (needle, token) if lower.exists(_.contains(needle)) => token }
  }
}
