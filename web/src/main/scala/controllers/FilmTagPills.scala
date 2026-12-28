package controllers

/** What a showtime token says about its screening: the film page groups its tag pills by it. */
enum TagKind(val key: String) derives CanEqual {
  case Dimension extends TagKind("dimension")
  case Version   extends TagKind("version")
  case Screen    extends TagKind("screen")
  case Access    extends TagKind("access")
}

/** One row of the film page's tag pills: a kind its showtimes vary in, and every token of it they carry, sorted. */
final case class TagRow(kind: TagKind, tokens: List[String])

/**
 * The film page's tag pills (`_filmTagPills`): a row per kind of showtime token -- dimension, language version,
 * screen format, accessibility -- that the film's showtimes actually VARY in (the owner, 2026-12-22: "only show
 * options if showtimes on the page actually vary in values of that tag"). Tapping a pill narrows the showings to
 * the slots carrying it (`film.scala.html`'s `applyFilters`). Held to the vectors iOS's and Android's
 * `FilmTagPills` read too (`test/resources/format-tag-pills.json`), so the three clients offer the same rows.
 */
object FilmTagPills {

  /** The screen formats of `ScreeningTokens`' vocabulary: what the projector and room do, beyond the dimension. */
  val ScreenTokens: Set[String] = Set("IMAX", "4DX", "4DE", "4D", "SCREENX", "ICE", "ISENSE", "PLF", "EPIC", "INFINITY",
    "DBOX", "LASER", "HDR", "HFR", "ATMOS", "DOLBY", "4K", "70MM", "35MM", "16MM", "VIP", "PREMIUM")

  /** The per-screening accessibility features of the vocabulary. */
  val AccessTokens: Set[String] = Set("AD", "OC")

  /** Every token that is not a language version: what the browser's `slotTokensOf` reads a slot's version against
   *  (`_sharedJsConfig`'s `NON_VERSION_TOKENS`). */
  val NonVersionTokens: Set[String] = FilmFormat.DimensionTokens ++ ScreenTokens ++ AccessTokens

  /** A token's kind: anything not a dimension, screen format or accessibility feature is a language version
   *  (NAP, DUB, VOSE, OmU, a language's own name). */
  def kindOf(token: String): TagKind =
    if FilmFormat.DimensionTokens.contains(token) then TagKind.Dimension
    else if ScreenTokens.contains(token) then TagKind.Screen
    else if AccessTokens.contains(token) then TagKind.Access
    else TagKind.Version

  /** A slot's tokens as the pills read them: one naming no dimension is `FilmFormat.ImpliedDimension`, and one naming
   *  no language version is the country's `impliedVersion` where it has one (Poland's NAP). */
  def slotTokens(tokens: Set[String], impliedVersion: Option[String]): Set[String] = {
    val dimensioned = FilmFormat.withDimension(tokens)
    if dimensioned.exists(kindOf(_) == TagKind.Version) then dimensioned else dimensioned ++ impliedVersion
  }

  /** The rows for slots of these `formats`: a kind is offered when the slots' tokens of it differ (carrying none of
   *  it is a value too), each slot read by [[slotTokens]]; a token-less slot sits out. */
  def rows(formats: Seq[Seq[String]], impliedVersion: Option[String]): List[TagRow] = {
    val slots = formats.filter(_.nonEmpty).map(tokens => slotTokens(tokens.toSet, impliedVersion))
    TagKind.values.toList.flatMap { kind =>
      val ofKind = slots.map(_.filter(kindOf(_) == kind))
      Option.when(ofKind.distinct.sizeIs > 1)(TagRow(kind, ofKind.flatten.distinct.sorted.toList))
    }
  }

  /** The rows for every slot of `film`, every cinema and day, in `country`. */
  def rows(film: FilmSchedule, country: models.Country): List[TagRow] =
    rows(film.showings.flatMap(_._2).flatMap(_.showtimes).map(_.format), country.impliedVersionToken)
}
