package models

/**
 * Fully-resolved, read-only projection of a film's cross-cinema metadata —
 * every merged value materialised from a [[MovieRecord]]'s per-source `data`
 * map, with the source data itself dropped. One document per film in the
 * `web_movies` collection.
 *
 * The web read path serves from these instead of re-deriving the merge on
 * every request, and — crucially — a `web_movies` document changes only when a
 * film's metadata/enrichment actually changes. A showtime-only edit touches no
 * field here, so the web's change-stream delta for it carries nothing from this
 * collection (the screening document alone moves). See [[CityScreening]].
 *
 * `_id` is the same identity as the source `movies` row (`sanitize(title)|year`
 * — see `ReadModelProjection.filmId`), so a screening document's `filmId` joins
 * straight back to it.
 */
case class ResolvedMovie(
  _id:                CardId,
  title:              String,
  // Genuinely-distinct original (production-language) title — already filtered
  // for the case where it merely repeats the display title — so clients render
  // it unconditionally. None when there's nothing worth showing.
  originalTitle:      Option[String],
  posterUrl:          Option[String],
  fallbackPosterUrls: Seq[String],
  runtimeMinutes:     Option[Int],
  releaseYear:        Option[Int],
  genres:             Seq[String],
  countries:          Seq[String],
  directors:          Seq[String],
  cast:               Seq[String],
  // City-INDEPENDENT synopsis fallback: the best blurb from TMDB/IMDb/Filmweb
  // only (no cinema). Served wherever `synopsisByCity` carries no override for
  // the city being viewed, so a city with no cinema blurb of its own shows
  // TMDB's rather than another city's cinema text. See `synopsisFor`.
  synopsis:           Option[String],
  // Ready-to-embed trailer URLs (raw URLs already mapped through
  // `TrailerEmbed.embedUrlFor` and deduped), so clients embed without further
  // transformation.
  trailerUrls:        Seq[String],
  ratings:            ResolvedRatings,
  // Equal-weight average of the present ratings on a 0–10 scale — the grid's
  // "Ocena" sort key (rendered into the card's `data-rating`).
  weightedRating:     Double,
  // Per-city synopsis overrides, keyed by `City.slug`: the best blurb chosen
  // among the cinemas screening this film IN that city plus TMDB/IMDb. Only
  // cities whose pick differs from the city-independent `synopsis` fallback are
  // stored (most don't), keeping the document small and a metadata change
  // confined to the affected cities. Read via `synopsisFor(city)`. Defaulted —
  // and placed last — so positional constructors and legacy `web_movies`
  // documents written before this field both stay valid (the codec ignores
  // absent fields, restoring this as `Map.empty`).
  synopsisByCity:     Map[String, String] = Map.empty,
  // Age rating / certificate to badge on the card + detail (UK BBFC "15"/"PG"/…).
  // Verbatim from the screening venue (cinema-first — see `MovieRecord.ageRating`).
  // `None` where no source carries one (e.g. PL today), so clients render the badge
  // only when present. Defaulted + last so legacy `web_movies` docs and positional
  // constructors stay valid (the codec restores an absent field as `None`).
  ageRating:          Option[String]      = None,
  // The film's rendered Open Graph share card (one per film, drawn in the deployment's language, the
  // one crawlers see) as its path under `/share-cards/<country>/` with the version it was drawn at:
  // `<film>.jpg?v=<version>`. The file is overwritten by every re-render; the version makes the URL
  // new when the card is. The web points `og:image` at it when present and at the city card when not. Written by the projection from the store's state (see
  // `services.readmodel.ShareCardLedger`), never by the web. Defaulted + last, like the fields
  // above, so legacy documents decode to "no card".
  shareCard:          Option[String]      = None,
  // Published by the first-publish gate's timeout, before its share card existed — so a
  // preview scraper may have cached the fallback image for it. Cleared once the card lands;
  // the worker then asks Facebook to scrape the film's pages again.
  shareCardPending:   Boolean             = false,
  // Curated spellings of the title the search matches besides the shown one: each metadata
  // source's original title (TMDB's native, IMDb's and Filmweb's, which romanise it the way the
  // language does: "Toki o Kakeru Shōjo", "Khers nist") and TMDB's English title. Never the shown
  // title again. Defaulted + last, like the fields above, so legacy documents decode to none.
  searchTitles:       Seq[String]         = Seq.empty,
  // The film's identity is PROVISIONAL: the identity model's take is Pending -- decided on the inputs as they stand
  // while an answer it reads is not filed yet (`MovieRecord.tmdbProvisional`). The card and the API mark it; the film
  // shown is the take as decided now, never an earlier one. Defaulted + last, so legacy documents decode as decided.
  provisional:        Boolean             = false
) derives CanEqual {
  /** Readable alias for the Mongo `_id`. */
  def id: CardId = _id

  /** The synopsis to show for `city`: its per-city override when one was
   *  projected (a cinema there wrote a better blurb than the TMDB/IMDb
   *  fallback), else the city-independent `synopsis`. Never another city's
   *  cinema text — the fallback is cinema-free by construction. */
  def synopsisFor(city: City): Option[String] =
    synopsisByCity.get(city.slug.value).orElse(synopsis)

  /** This film as `country` serves it — see [[ResolvedRatings.servedIn]]. Itself, not a
   *  copy, wherever nothing is withheld. */
  def servedIn(country: Country): ResolvedMovie =
    if (country.filmwebEnabled) this else copy(ratings = ratings.servedIn(country))
}

/**
 * The four external ratings plus their resolved click-through URLs. The
 * Metacritic / Rotten Tomatoes / Filmweb URLs are always populated (each falls
 * back to a search URL when we hold no direct link), so they're plain strings;
 * the IMDb URL is `None` until an IMDb id is known. Numeric scores stay
 * optional. Mirrors the `ApiRatings` shape the web emits.
 */
case class ResolvedRatings(
  imdb:              Option[Double],
  imdbUrl:           Option[String],
  metascore:         Option[Int],
  metacriticUrl:     String,
  rottenTomatoes:    Option[Int],
  rottenTomatoesUrl: String,
  filmweb:           Option[Double],
  filmwebUrl:        String
) {
  /** Whether the IMDb link is to the film's own page (an IMDb id is known), rating or not. */
  def imdbLinked: Boolean = imdbUrl.exists(_.nonEmpty)

  /** Whether the Filmweb link is to the film's own page, not the derived search-page fallback
   *  (or empty, where Filmweb is not served): a pill can link there before Filmweb has a rating. */
  def filmwebLinked: Boolean = filmwebUrl.nonEmpty && !RatingSearchUrls.isFilmwebSearch(filmwebUrl)

  /** These ratings as `country` serves them. Filmweb is a Polish site, so where the
   *  country does not wire it there is no Filmweb score and no link — whatever the
   *  stored row says: the projection derives a Filmweb search URL for every film, and
   *  a row projected abroad is not re-projected for a change no Polish row shows. The
   *  empty URL is the one every surface declines to link (`WebHref` takes only
   *  http(s)), and the value a stored row missing the field decodes to. */
  def servedIn(country: Country): ResolvedRatings =
    if (country.filmwebEnabled) this else copy(filmweb = None, filmwebUrl = "")
}
