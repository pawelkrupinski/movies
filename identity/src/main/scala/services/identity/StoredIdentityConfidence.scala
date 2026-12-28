package services.identity

import models.{MovieRecord, SourceData, TitleSearch, Tmdb}
import services.identity.measures.IdentityMeasures.ListingFilm
import services.identity.measures.{Film, Measure, MeasuredListing, PinnedGateMeasures}

/**
 * How sure a STORED film's TMDB identity is, from the evidence the row itself keeps — the rating
 * gate's confidence (docs/design/identity-resolver.md §15). The row's TMDB slot is the film; each
 * venue slot is a listing, measured against it with the calibration's own measures
 * ([[PinnedGateMeasures.listingFilm]]): title, original title, year, director, runtime and country
 * agreement (the gate's frozen measures, [[PinnedGateMeasures]], for its pinned artefact), and how many OTHER venues listing the same title back the film by their own year or
 * director (`venues.corroborating`). A venue's detail-page facts are part of its slot, so they
 * count too. The score is [[IdentityCalibration.probability]] over those measures; nothing here
 * weighs or thresholds anything itself.
 *
 * How the row's tmdbId was concluded (`tmdbBasis`) is never read: most rows predate it, and the
 * evidence is what says whether a title-only match is right.
 *
 * The film's standing in each listing title's own TMDB title search is part of the evidence: the
 * TMDB slot keeps it per title (`SourceData.titleSearches`, measured at resolution by
 * [[PinnedGateMeasures.titleSearch]]) as the film's rank and its same-titled rivals — what makes a
 * bare exact title that TMDB knows as one film credible, and a banner or namesake not. A listing
 * title with no stored search (a row resolved before the field existed, a venue that listed the
 * film later) leaves both out, weighing nothing. Popularity is never used: measured, it adds
 * nothing to rank and rivals (docs/design/identity-resolver.md §13.2).
 */
object StoredIdentityConfidence {

  /** TMDB's record of the film as the row stores it (its TMDB slot). Directors and countries the
   *  slot does not carry are unknown, not "none credited". */
  def film(tmdb: SourceData): Film = Film(
    title             = tmdb.title.getOrElse(""),
    originalTitle     = tmdb.originalTitle.filter(_.trim.nonEmpty),
    alternativeTitles = tmdb.englishTitle.filter(_.trim.nonEmpty).toSeq,
    year              = tmdb.releaseYear,
    runtime           = tmdb.runtimeMinutes.filter(_ > 0),
    directors         = Some(tmdb.director.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty),
    countries         = Some(tmdb.countries.flatMap(PinnedGateMeasures.countryCode).distinct).filter(_.nonEmpty))

  /** One venue slot as the measures read a listing (as `services.identity.Listing.of` does). */
  def listing(slot: SourceData): MeasuredListing = {
    val title = slot.title.orElse(slot.rawTitle).getOrElse("")
    MeasuredListing(
      title         = title,
      rawTitle      = slot.rawTitle.filter(_ != title),
      originalTitle = slot.originalTitle.map(_.trim).filter(_.nonEmpty),
      year          = slot.releaseYear,
      runtime       = slot.runtimeMinutes.filter(_ > 0),
      directors     = slot.director.map(_.trim).filter(_.nonEmpty).distinct.sorted,
      countries     = slot.countries.map(_.trim).filter(_.nonEmpty).distinct.sorted)
  }

  /** One listing's measures against the film, with `venues` (every venue slot of the row, by
   *  venue) as its corroborating family — the venues listing the same title key — and `searches`
   *  the film's stored title searches. */
  def measures(film: Film, venue: String, listing: MeasuredListing, venues: Seq[(String, MeasuredListing)],
               searches: Seq[TitleSearch]): Map[String, Measure] = {
    val titleKey = PinnedGateMeasures.key(listing.title)
    val family   = venues.filter { case (_, l) => PinnedGateMeasures.key(l.title) == titleKey }
    measured(film, listing, titleKey, PinnedGateMeasures.corroboratingVenues(film, family, venue), searches)
  }

  /** One listing's measures, its title key and its corroborating count already worked out. */
  private def measured(film: Film, listing: MeasuredListing, titleKey: String, corroborating: Int,
                       searches: Seq[TitleSearch]): Map[String, Measure] = {
    val search   = searches.find(_.titleKey == titleKey)
    val measured = PinnedGateMeasures.listingFilm(listing, film, search.flatMap(_.rank), search.fold(0)(_.rivals),
      corroborating) - "popularity.log2"
    if search.isDefined then measured else measured -- PinnedGateMeasures.RankingPriors
  }

  /** The film's confidence: its best-evidenced listing's calibrated probability. The ratings are
   *  the TMDB film's, so one venue whose facts (with its family's) establish that film is enough;
   *  a venue that publishes nothing neither establishes nor refutes it. None without a TMDB
   *  record or a venue listing: nothing to measure.
   *
   *  Each listing's [[measures]], with every title key and each family's corroborating venues worked out once, not
   *  once per listing: a film a few hundred venues list (Germany's "Shaun das Schaf" at 440) asked them per pair,
   *  ~10% of a Germany convergence row's CPU (JFR, 2026-10-27). Listings alike in all but venue that count the same
   *  corroboration are measured once. */
  def of(film: Film, venues: Seq[(String, MeasuredListing)], searches: Seq[TitleSearch], calibration: IdentityCalibration): Option[Double] = {
    val keyed  = venues.map { case (venue, l) => (venue, l, PinnedGateMeasures.key(l.title)) }
    val backed = keyed.groupBy(_._3).view.mapValues(family => PinnedGateMeasures.corroborating(film, family.map(v => v._1 -> v._2))).toMap
    val scored = scala.collection.mutable.HashMap.empty[(MeasuredListing, String, Int), Double]
    keyed.map { case (venue, l, titleKey) =>
      val corroborating = (backed(titleKey) - venue).size
      scored.getOrElseUpdate((l, titleKey, corroborating), {
        // The search standing can lend a listing confidence, never withdraw it: a film its own
        // facts establish is not doubted for ranking seventh among namesakes. The same rule the
        // resolver's vetoes follow (`IdentityResolver.factsProbability`): rank and rivals are
        // ambiguity, not evidence of a different film, and their weights are the label-selection
        // sensitive ones (docs/design/identity-resolver.md §14.6).
        val withSearch = measured(film, l, titleKey, corroborating, searches)
        calibration.probability(ListingFilm, withSearch) max
          calibration.probability(ListingFilm, withSearch -- PinnedGateMeasures.RankingPriors)
      })
    }.maxOption
  }

  def of(record: MovieRecord, calibration: IdentityCalibration): Option[Double] =
    record.data.get(Tmdb).filter(_ => record.tmdbId.isDefined).flatMap { tmdb =>
      of(film(tmdb), record.cinemaShowings.map { case (cinema, slot) => cinema.displayName -> listing(slot) }, tmdb.titleSearches,
        calibration)
    }
}
