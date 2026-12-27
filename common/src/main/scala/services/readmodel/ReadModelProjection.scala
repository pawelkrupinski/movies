package services.readmodel

import tools.Spaces.trimmed
import models.*
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

/**
 * Pure projection from a stored `MovieRecord` row to the denormalised read
 * model the web serves: one [[ResolvedMovie]] (merged metadata, no source
 * data) plus one [[CityScreening]] per (city, cinema) the film currently
 * screens in.
 *
 * No clock, no I/O — every value is a deterministic function of the input row
 * and the [[services.evidence.LatestTitleYear]] its caller hands in (the cap on a
 * year read out of a title, which only New Year moves), so the same row always
 * projects to identical documents. That determinism is
 * what the projector's minimal-write diff relies on: a row whose metadata is
 * unchanged projects to the same `ResolvedMovie` and is skipped; a row where
 * one cinema's showtimes changed projects to the same documents except that
 * cinema's `CityScreening`.
 *
 * Resolution logic itself stays on [[MovieRecord]] — this object only
 * *materialises* its accessors, so there's still one source of truth for how a
 * field is merged across sources.
 */
object ReadModelProjection {

  /** The film identity: the source row's permanent [[models.FilmId]], as is.
   *
   *  It used to be re-derived here as `sanitize(title)|resolvedYear`, which made the
   *  card follow the row's spelling: every settle that re-spelled a title — the slot
   *  vote flipping between two decorated Cineworld listings, a shouting variant winning
   *  for a tick — pruned the card and its screenings and wrote them again under a new
   *  id, ~290 prunes a day. The row's id never changes, so neither does the card's:
   *  a retitle now re-projects the same documents with a new title. (The resolved-year
   *  trick that collapsed a not-yet-settled `kumotry|2025` + `kumotry|2026` pair onto
   *  one card is not needed any more — a row that concludes its year keeps its id.) */
  def filmId(stored: StoredMovieRecord): CardId = CardId.of(stored.id)

  /** A cheap content hash over EXACTLY the inputs the projected METADATA depends on —
   *  everything the row carries EXCEPT `SourceData.showtimes`. The metadata half of a
   *  projection ([[resolve]] / [[synopsisByCity]] / [[ratingsFor]] and the display-title
   *  [[partition]]) never reads showtimes: `MovieRecord.cities` / `synopsisForCity`
   *  key off cinema-slot PRESENCE (`cinemaData.keySet`), and `partition` groups slots by their
   *  reported title — so a showtime-only change at an already-present cinema leaves this hash
   *  UNCHANGED, while a rating / synopsis / new-cinema (→ new city, new title-variant) change
   *  SHIFTS it. [[ReadModelProjector]] keys its metadata cache on this to reuse the projected
   *  `ResolvedMovie` across showtime-only churn and recompute only the cheap screenings half.
   *
   *  Hashing a showtimes-stripped view of the WHOLE record — not an enumerated field list — is
   *  deliberate: the load-bearing danger is a MISSED metadata input serving stale metadata, and
   *  a whole-record hash cannot miss one (no metadata accessor reads showtimes, so stripping only
   *  them is provably a superset of every metadata input). A 32-bit collision would reuse stale
   *  metadata until the row's next change re-projects it — self-healing, the same tolerance the
   *  projector's `##` document diff already accepts. */
  def metadataHash(stored: StoredMovieRecord): Int = {
    val metaSlots = stored.record.data.view.mapValues(_.copy(showtimes = Nil)).toMap
    (stored.title, stored.year, stored.record.copy(data = metaSlots)).##
  }

  /** Materialise the merged metadata view. `stored.title` is the cache-key
   *  anchor (`StoredMovieDto.fromStorage` derives it from the `_id`); we
   *  pass it through `displayTitle` exactly as the web's `toSchedules` does so
   *  the resolved title is byte-identical to the pre-split output. */
  def resolve(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): ResolvedMovie = {
    val r     = stored.record
    val title = r.displayTitle(stored.title, normalizer)
    ResolvedMovie(
      _id                = filmId(stored),
      title              = title,
      originalTitle      = r.distinctOriginalTitle(title),
      posterUrl          = r.posterUrl,
      fallbackPosterUrls = r.fallbackPosterUrls,
      runtimeMinutes     = r.runtimeMinutes,
      releaseYear        = r.resolvedYear,   // TMDB's year is authoritative for display, as for the key
      genres             = r.genres,
      countries          = r.countries,
      directors          = r.director,
      cast               = r.cast,
      synopsis           = r.synopsisNonCinema,
      synopsisByCity     = synopsisByCity(r),
      trailerUrls        = r.trailerUrls.flatMap(TrailerEmbed.embedUrlFor).distinct,
      ratings            = ratingsFor(r, title),
      weightedRating     = r.weightedRating,
      ageRating          = r.ageRating,
      searchTitles       = searchTitlesOf(r, title),
      provisional        = r.isProvisional
    )
  }

  /** The metadata sources whose original titles the search matches: TMDB's is the native title,
   *  IMDb's and Filmweb's usually the romanisation its language uses. */
  private val SearchTitleSources: Seq[Source] = Seq(Tmdb, Imdb, Filmweb)

  /** [[ResolvedMovie.searchTitles]]: those sources' original titles and TMDB's English title, each
   *  once (by case), none the shown `title` again. */
  private def searchTitlesOf(r: MovieRecord, title: String): Seq[String] = {
    val spellings = SearchTitleSources.flatMap(r.data.get).flatMap(_.originalTitle) ++ r.tmdbSlot.flatMap(_.englishTitle)
    spellings.map(_.trimmed).filter(_.nonEmpty).filterNot(_.equalsIgnoreCase(title.trimmed)).distinctBy(_.toLowerCase(java.util.Locale.ROOT))
  }

  /** Per-city synopsis overrides for the read model, keyed by `City.slug`. For
   *  each city the film screens in, the city-scoped pick ([[MovieRecord.synopsisForCity]]
   *  — that city's cinemas + TMDB/IMDb) is stored ONLY when it differs from the
   *  city-independent `synopsisNonCinema` fallback `ResolvedMovie.synopsis` holds.
   *  Most cities have no cinema blurb richer than TMDB's, so they tie the fallback
   *  and are omitted — the map carries only the genuine per-city exceptions, and
   *  `ResolvedMovie.synopsisFor` falls back for the rest. */
  private def synopsisByCity(r: MovieRecord): Map[String, String] = {
    val fallback = r.synopsisNonCinema
    r.synopsesForCities(r.cities).flatMap { case (city, scoped) =>
      if scoped != fallback then scoped.map(city.slug.value -> _) else None
    }.toMap
  }

  /** Materialise a record's per-source ratings + their click-through URLs into
   *  the flat [[ResolvedRatings]] the web renders. Shared by [[resolve]] and the
   *  `/debug` table so both show identical rating links. `title` is the display
   *  title the [[models.RatingLinks]] fallbacks key off when a source supplies no direct URL. */
  def ratingsFor(r: MovieRecord, title: String): ResolvedRatings =
    ResolvedRatings(
      imdb              = r.imdbRating,
      imdbUrl           = RatingLinks.imdb(r),
      metascore         = r.metascore,
      metacriticUrl     = RatingLinks.metacritic(r, title),
      rottenTomatoes    = r.rottenTomatoes,
      rottenTomatoesUrl = RatingLinks.rottenTomatoes(r, title),
      filmweb           = r.filmwebRating,
      filmwebUrl        = RatingLinks.filmweb(r, title)
    )

  /** One `CityScreening` per (city, cinema) the film currently screens in.
   *  A cinema slot with no showtimes, or one that maps to no city, contributes
   *  nothing — matching the web's existing rule that only this-city cinemas'
   *  showtimes surface. Showtimes are sorted into a canonical order so the document
   *  is a pure function of the showtime *set*, not of upstream scrape order —
   *  reordering upstream can't churn the diff. */
  def screenings(stored: StoredMovieRecord): Seq[CityScreening] =
    screeningsFor(stored.record.cinemaShowings, filmId(stored))

  /** One `CityScreening` per (city, cinema) for the given cinema slots, keyed
   *  under `fid`. Shared by [[screenings]] (all of a row's cinema slots) and the
   *  per-variant split (only the slots that reported one display title). Within a
   *  variant a venue has at most one slot, so no two screenings collide on `_id`. */
  private def screeningsFor(showings: Seq[(Cinema, SourceData)], fid: CardId): Seq[CityScreening] =
    venuesFor(showings, fid).map(_.screening)

  /** A venue row's id: its card's, the city's slug and the venue's display name. */
  private[readmodel] def screeningId(card: CardId, city: City, cinema: Cinema): ScreeningId =
    ScreeningId(s"$card|${city.slug}|${cinema.displayName}")

  /** The venues [[screeningsFor]] builds a row for, each with its inputs gathered but the
   *  row not yet built — what lets the projector skip building a venue whose inputs it has
   *  already written.
   *
   *  ONE ROW PER (card, city, cinema), CARRYING EVERY SLOT'S SHOWTIMES. A venue can hold
   *  TWO slots of one film whose keys differ but whose titles now agree — the venue
   *  re-listed the film and the old slot key outlived the rename, so `movie_slots` holds
   *  both `…␟terminator2dziensadu` and `…␟terminator2dziensadu35rocznica`, each titled
   *  "Terminator 2: Dzień sądu 35. Rocznica". Both land in the same display-title variant
   *  and compose the same `_id`, and this used to build one `CityScreening` per slot: the
   *  later one won whichever map the caller folded them into, and when the loser was the
   *  slot the scrape had just refreshed, the site served the DEAD half. Measured on
   *  production 2026-09-08 — nine Polish cities each serving one film with no showtimes
   *  while the corpus had them, for days, invisible to the prune (the row exists) and to
   *  the heal (its id exists). Unioning is the only answer that cannot lose a showtime and
   *  does not depend on which slot came first; a venue with one slot, the overwhelming
   *  case, is untouched by it. */
  private def venuesFor(showings: Seq[(Cinema, SourceData)], fid: CardId): Seq[VenueScreening] =
    showings.flatMap { case (cinema, slot) =>
      if slot.showtimes.isEmpty then None
      else City.forCinema(cinema).map(city => (screeningId(fid, city, cinema), city, cinema, slot))
    }
      .groupBy(_._1).toSeq
      .collect { case (id, entries @ Seq((_, city, cinema, _), _*)) =>
        new VenueScreening(id, fid, city, cinema, entries.map(_._4))
      }
      .sortBy(_._id)

  /** The row one venue holding `slot` would build under card `fid` — None when the slot has no
   *  showtimes or the cinema maps to no city. The single-venue form of [[venuesFor]]. */
  private[readmodel] def venueOf(cinema: Cinema, slot: SourceData, fid: CardId): Option[VenueScreening] =
    venuesFor(Seq(cinema -> slot), fid).headOption

  object VenueScreening {
    /** `showtimes` each once, in their order — `showtimes` itself when no two are equal, as one
     *  slot's nearly always are, so a venue builds no second copy of them. */
    private[readmodel] def distinct(showtimes: Seq[Showtime]): Seq[Showtime] =
      if showtimes.lengthCompare(1) <= 0 then showtimes
      else {
        val seen = new java.util.HashSet[Showtime](showtimes.size * 2)
        if showtimes.forall(seen.add) then showtimes else showtimes.distinct
      }
  }

  /** One venue's screenings row, before it is built: its id and EVERYTHING the row is
   *  built from — the card, the city, the cinema and the venue's slots in this variant, in
   *  the slots' own order. The row is a pure function of those, so two venues with equal
   *  [[inputHash]]es build equal rows (bar a 32-bit collision, which leaves one row stale
   *  until its venue changes again — the tolerance the projector's hash diff already has). */
  final class VenueScreening private[readmodel] (val _id: ScreeningId, fid: CardId, city: City, cinema: Cinema, slots: Seq[SourceData]) {
    /** Over the fields the row reads, spelled out: `SourceData`'s own hash deliberately
     *  leaves its showtimes out (identity is showtime-agnostic), so hashing the slots whole
     *  would call a showtime change "unchanged" — exactly the change this must see. */
    def inputHash: Int = (fid, city.slug, cinema.displayName, slots.map(slot => (slot.filmUrl, slot.showtimes)), listingKeys).##

    /** The venue listings this row's showtimes come from — the slot stamp's own derivation, so a
     *  row and the side rows it was projected from name the same listings. */
    private lazy val listingKeys: Seq[String] =
      slots.flatMap(ListingKey.ofVenueSlot(cinema, _)).map(ListingKey.serialised).distinct.sorted

    /** How many of the film's slots this venue's row unions. */
    def slotCount: Int = slots.size

    /** The city this venue's row is filed under. */
    def citySlug: CitySlug = city.slug

    /** The venue's showtimes across its slots, each once — the SET its row lists, before the
     *  row's canonical ordering. Derived once, and the row built from it. */
    lazy val showtimes: Seq[Showtime] = slots match {
      case Seq(only) => VenueScreening.distinct(only.showtimes)
      case _         => slots.flatMap(_.showtimes).distinct
    }

    /** Showtimes are sorted into a canonical order so the row is a pure function of the
     *  showtime SET, not of upstream scrape order. Each showtime's sort key is built once, not on
     *  every comparison as `sortBy` would; the sort is stable either way, so the order is the same. */
    lazy val screening: CityScreening = CityScreening(
      _id       = _id,
      filmId    = fid,
      city      = city.slug,
      cinema    = cinema.displayName,
      // The first slot that names one, in the slots' own order, so a rename that drops
      // the link does not blank an address the other slot still carries.
      filmUrl   = slots.iterator.flatMap(_.filmUrl).nextOption(),
      showtimes = showtimes.map(st => (st.dateTime.toString, st.bookingUrl.getOrElse(""), st.format.mkString(",")) -> st)
        .sortBy(_._1).map(_._2),
      listingKeys = listingKeys
    )
  }

  /** One display-title variant of a SPLIT row: the slot keys that reported the title,
   *  the record scoped to them, the title the card shows and the card's id — each
   *  derived once, by [[partition]], for every question later asked of the variant. */
  private[readmodel] final case class Variant(sources: Set[Source], scoped: MovieRecord, title: String, filmId: CardId)

  /** A row's display-title partition, with every question the read model asks of a
   *  row answered from ONE derivation of its variants.
   *
   *  The projector asks a row for its card ids, its screening ids and its projection
   *  in one sweep, and each answer used to re-partition the slots — and re-derive every
   *  variant's scoped record, display title and card id — from scratch, so one row was
   *  partitioned two or three times per pass. The four questions are methods here; the
   *  same-named object functions stay for a caller with a single question.
   *
   *  `split` is empty for the overwhelming common case of a row whose slots all report
   *  one title-key (or a TMDB-only row with no slots): such a row projects exactly ONE
   *  card, byte-identical to [[resolve]]/[[screenings]], so an unsplit film never churns.
   *  Only a genuinely multi-title record (Cyrillic / English-alias / banner-prefixed
   *  listings of one film) carries one [[Variant]] per group, in key order. */
  final class Partition private[readmodel] (val stored: StoredMovieRecord, normalizer: TitleNormalizer, split: Seq[Variant],
                                            /** The group a slot with no title of its own falls into. */
                                            private[readmodel] val anchorKey: String,
                                            /** The card each display-title group's venues are filed under, by
                                             *  [[partition]]'s group key. */
                                            private[readmodel] val cardByGroup: Map[String, CardId]) {

    /** Every read-model film id the row projects to — one per display-title variant.
     *  The read-model reconcile uses this to know which `web_movies` ids are still
     *  live for a row, so a split-off variant card isn't pruned as an orphan. */
    def filmIds: Seq[CardId] =
      if split.isEmpty then Seq(filmId(stored)) else split.map(_.filmId)

    /** Every `web_screenings` id the row's cinema slots could project to, one per
     *  (variant card, city, cinema) — the ids [[screeningsFor]] would emit if each slot
     *  had showtimes, so it can be asked of a slots-only row. The heals use it to find a
     *  venue the source lists but the read model lacks: a slot written after the row's
     *  last projection stayed invisible while nothing else touched the row (Palace
     *  Cinema Kent, 2026-09-07). A slot that turns out to carry no showtimes projects
     *  nothing, so over-asking costs one idempotent re-projection, never a wrong row. */
    def screeningIds: Seq[ScreeningId] = {
      def idsFor(showings: Seq[(Cinema, SourceData)], fid: CardId): Seq[ScreeningId] =
        showings.flatMap { case (cinema, _) => City.forCinema(cinema).map(screeningId(fid, _, cinema)) }
      if split.isEmpty then idsFor(stored.record.cinemaShowings, filmId(stored))
      else split.flatMap(variant => idsFor(variant.scoped.cinemaShowings, variant.filmId))
    }

    /** The split projection: one `(ResolvedMovie, screenings)` per display-title
     *  variant. The unsplit row yields exactly [[project]]'s pair; a multi-title record
     *  fans out into several cards that share year/director/cast/ratings but carry
     *  their own title, synopsis and screening subset. */
    def projectAll(using LatestTitleYear): Seq[(ResolvedMovie, Seq[CityScreening])] = moviesAll.zip(screeningsAll)

    /** The METADATA half of [[projectAll]] — one card per display-title variant, in the
     *  same order — without building a single screenings row. */
    def moviesAll(using LatestTitleYear): Seq[ResolvedMovie] =
      if split.isEmpty then Seq(resolve(stored, normalizer))
      else {
        // The shared facts are one `resolve` of the whole record, not one per card.
        val shared = resolve(stored, normalizer)
        split.map(variantMovie(stored, shared, _))
      }

    /** The SCREENINGS half of [[projectAll]] — one screenings list per display-title
     *  variant — WITHOUT materialising the `ResolvedMovie` metadata. Byte-identical to
     *  `projectAll.map(_._2)`, but skips the costly `resolve` / [[synopsisByCity]] /
     *  ratings work per row, for callers that only need the per-(city,cinema) showtime
     *  buckets. */
    def screeningsAll: Seq[Seq[CityScreening]] = venuesAll.map(_.map(_.screening))

    /** [[screeningsAll]] with each row's inputs gathered but the row not yet built — so a
     *  caller that already wrote a venue's row from the same inputs can skip building it. */
    def venuesAll: Seq[Seq[VenueScreening]] =
      if split.isEmpty then Seq(venuesFor(stored.record.cinemaShowings, filmId(stored)))
      else split.map(variant => venuesFor(variant.scoped.cinemaShowings, variant.filmId))
  }

  /** Partition a row's cinema slots by the SANITIZED form of their reported title —
   *  the exact key the `movies` collection used to split rows by before same-film
   *  records were merged across titles. So a film a cinema lists under a Cyrillic /
   *  English / banner-prefixed title forms its own group even though it now shares one
   *  stored record (one tmdbId, one set of merged facts) with the Polish listing. A
   *  cinema slot with no reported title falls into the record's anchor key
   *  (`sanitize(stored.title)`). Groups are sorted by key for deterministic output. */
  def partition(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): Partition = {
    val anchorKey = anchorKeyOf(stored, normalizer)
    val groups = stored.record.cinemaSlots
      .groupBy { case (_, slot) => titleKeyOf(slot, normalizer).getOrElse(anchorKey) }
      .view.mapValues(_.map(_._1).toSet).toSeq
      .sortBy(_._1)
    val shown = groups.map { case (key, sources) =>
      val scoped = stored.record.scopedToSources(sources)
      val title  = scoped.displayTitle(stored.title, normalizer)
      key -> Variant(sources, scoped, title, cardId(stored, anchorKey, title, normalizer))
    }
    val split = splitCards(stored, shown.map(_._2), normalizer)
    val cardByGroup =
      if split.isEmpty then groups.map(_._1 -> filmId(stored)).toMap
      else shown.map { case (key, variant) => key -> variant.filmId }.toMap
    new Partition(stored, normalizer, split, anchorKey, cardByGroup)
  }

  /** The film id for one display-title variant. The variant that carries the row's own
   *  title keeps the plain film id — so the card an unsplit film already has is unchanged
   *  the moment a second variant (a banner-prefixed listing) joins — and every other
   *  variant is the film id plus its sanitized variant title. `~` is not a character
   *  `sanitize` emits, nor one any read-model id composition uses (`|` joins city and
   *  cinema onto a screening id). */
  private def cardId(stored: StoredMovieRecord, anchorKey: String, title: String, normalizer: TitleNormalizer): CardId = {
    val variant = normalizer.sanitize(title)
    if variant == anchorKey then filmId(stored) else CardId(s"${filmId(stored)}~$variant")
  }

  /** The row's cards when it shows two or more, else Nil. Two groups can SHOW the same title, and so name the same
   *  card: the display drops a trailing year equal to the row's before it is keyed, so "Killer, The (1989)" (key
   *  killerthe) shows as "Killer, The" (key thekiller), the card "The Killer" names. They are one card: their slots
   *  merge into it, whatever order the groups come in. Two variants under one id made the projector write the card
   *  twice per pass, the second diffing against screenings the first had just replaced (Verify scrape recording run
   *  3189: Germany's churn-free tick rewrote 26 screenings of one film every tick, "key not found" on each). */
  private def splitCards(stored: StoredMovieRecord, shown: Seq[Variant], normalizer: TitleNormalizer)(using LatestTitleYear): Seq[Variant] = {
    val cards = shown.map(_.filmId).distinct
    if cards.sizeIs <= 1 then Nil
    else cards.map { id =>
      shown.filter(_.filmId == id) match {
        case Seq(one) => one
        case several  =>
          val sources = several.flatMap(_.sources).toSet
          val scoped  = stored.record.scopedToSources(sources)
          Variant(sources, scoped, scoped.displayTitle(stored.title, normalizer), id)
      }
    }
  }

  /** The group key of a row's cinema slots that report no title of their own: the row's own title, sanitized. */
  def anchorKeyOf(stored: StoredMovieRecord, normalizer: TitleNormalizer): String = normalizer.sanitize(stored.title)

  /** The group key a cinema slot reports: its own title, sanitized — `None` for a slot with no title, which falls into
   *  the row's anchor group ([[anchorKeyOf]]). A row whose slots fall into two or more groups projects one card per
   *  group ([[partition]]). */
  def titleKeyOf(slot: SourceData, normalizer: TitleNormalizer): Option[String] = slot.title.map(normalizer.sanitize)

  /** Single-question forms of the [[Partition]] methods, for a caller that asks a row
   *  one thing. A caller asking two or more derives the partition once instead. */
  def filmIds(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): Seq[CardId] =
    partition(stored, normalizer).filmIds
  def screeningIds(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): Seq[ScreeningId] =
    partition(stored, normalizer).screeningIds
  def projectAll(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): Seq[(ResolvedMovie, Seq[CityScreening])] =
    partition(stored, normalizer).projectAll
  def screeningsAll(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): Seq[Seq[CityScreening]] =
    partition(stored, normalizer).screeningsAll

  /** The card of one display-title variant. Shared facts (poster, year, genres,
   *  countries, director, cast, runtime, trailers, rating values, weighted
   *  rating) come from `shared`, the [[resolve]] of the FULL record; only the
   *  title and the synopsis pool (this variant's cinemas + the shared TMDB/IMDb
   *  fallback) are scoped to the group. Its screenings come from [[Partition.venuesAll]]. */
  private def variantMovie(stored: StoredMovieRecord, shared: ResolvedMovie, variant: Variant)(using LatestTitleYear): ResolvedMovie = {
    val r = stored.record
    shared.copy(
      _id            = variant.filmId,
      title          = variant.title,
      originalTitle  = r.distinctOriginalTitle(variant.title),
      // Synopsis is the one field scoped to the shown title: the city overrides
      // come from THIS variant's cinemas, the city-independent fallback stays
      // the shared TMDB/IMDb blurb (`synopsisNonCinema` ignores cinema sources,
      // so it's identical across variants).
      synopsis       = variant.scoped.synopsisNonCinema,
      synopsisByCity = synopsisByCity(variant.scoped),
      ratings        = ratingsFor(r, variant.title),
      // Scope the certificate to this variant's sources too — a split row's badge
      // should come from the cinema actually shown in the variant.
      ageRating      = variant.scoped.ageRating,
      searchTitles   = searchTitlesOf(r, variant.title)
    )
  }

  /** Both halves of the projection for ONE display-title variant — the
   *  single-card view. [[projectAll]] is the split-aware entry point production
   *  serves from; this stays the building block for the common single-title row
   *  and for callers that materialise one card (the `/debug` table, view specs). */
  def project(stored: StoredMovieRecord, normalizer: TitleNormalizer)(using LatestTitleYear): (ResolvedMovie, Seq[CityScreening]) =
    (resolve(stored, normalizer), screenings(stored))
}
