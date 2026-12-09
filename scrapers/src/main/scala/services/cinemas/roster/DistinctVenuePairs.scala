package services.cinemas.roster

import models.{Cinema, KinoMikro, MikroBronowice, UkRoster}

/**
 * Pairs of roster venues that LOOK like one venue listed twice — by name (the offline roster
 * audit, `CinemaRosterAuditSpec`) or by the booking sessions one's scrape lists
 * ([[CopiedFeedDetector]]) — and are genuinely two. One list for both checks, so a pair cleared by
 * one is cleared by the other and the reason is written down once.
 *
 * The programme matches below were found by the programme census that preceded the detector
 * (2026-09-23..30) and each checked against prod: the two venues are
 * in different towns (in the second block, different CITIES — the census's cross-city scope),
 * and their showtimes book through two different per-venue ticketing ids, so the upstream
 * holds two listings that a small chain (or an operator running two screens) happens to
 * programme alike. The session detector never flags such a pair — their sessions differ — so a new
 * entry is needed only for two venues that genuinely sell each other's sessions. Generated-roster venues
 * (Germany, Spain, the US) have no case object, so they are named by the display name they are
 * stored under — and a name a roster regeneration dropped is skipped (and said at boot, [[unresolvedNote]]), never a
 * failed load.
 */
object DistinctVenuePairs {
  private val cased: Set[Set[Cinema]] = Set(
    Set(KinoMikro, MikroBronowice),   // Kino Mikro (Juliusza Lea) and its second screen in Bronowice
    // Merlin Cinemas, Helston and St Ives: admit-one merlinhelston vs merlinstives
    Set(UkRoster("FloraCinemaHelston"), UkRoster("RoyalStIvesCinema")),
    // WTW Cinemas, Newquay and St Austell: wtwcinemas.co.uk/newquay vs /st-austell booking
    Set(UkRoster("WTWLighthouseNewquay"), UkRoster("WTWWhiteRiverCinema")),
    // Odeon's template schedule in two Essex towns: showtime ids 498-* vs 515-*, own screens
    Set(UkRoster("OdeonCinemaChelmsford"), UkRoster("OdeonCinemaColchester")),
    // S&B Cinemas' three Somerset towns: sandbcinemas.co.uk/<venue>/booknow per venue
    Set(UkRoster("RitzBurnhamOnSea"), UkRoster("TheAvenueCinemaMinehead")),
    Set(UkRoster("RitzBurnhamOnSea"), UkRoster("WestwayCinemaFrome")),
    Set(UkRoster("TheAvenueCinemaMinehead"), UkRoster("WestwayCinemaFrome")),

    // ── Two cities, 95%+ alike (the census's cross-city scope) ──
    // Abergavenny and Brecon: internet-ticketing sites BAKABE vs COLBRE, own perfcodes
    Set(UkRoster("BakerStreetCinemaAbergavenny"), UkRoster("ColiseumCinemaBrecon")),
    // Merlin Cinemas, Wellington and Tiverton: admit-one merlinwellington vs merlintiverton
    Set(UkRoster("MerlinWellesleyWellington"), UkRoster("TivoliTiverton")),
    // Odeon's template schedule: showtime ids 760-* (Llanelli), 757-* (Newark), 759-* (Swadlincote)
    Set(UkRoster("OdeonCinemaLlanelli"), UkRoster("OdeonCinemaNewark")),
    Set(UkRoster("OdeonCinemaLlanelli"), UkRoster("OdeonCinemaSwadlincote")),
  )

  /** Generated-roster pairs (Germany, Spain, the US), by the display name each is stored under. */
  private val byName: Seq[(String, String)] = Seq(
    // Cineplex on Lake Constance and in the Hegau: Filmstarts theatres A0313 vs A0323
    ("Cineplex Friedrichshafen", "Cineplex Singen"),
    // Cines Victoria, Extremadura: theatres E0372 (Don Benito) vs E0383 (Mérida)
    ("Cines Victoria Don Benito", "Cines Victoria Mérida"),
    // Atlantic Beach and Emerald Isle, NC: formovietickets chains atlanticstation vs emeraldplantaion
    ("Atlantic Station Cinema", "Emerald Plantation Cinemas"),
    // Jordan's Furniture's two IMAX domes, Natick and Reading, sharing one release slate
    ("IMAX 3D Natick (Jordan's)", "IMAX 3D Reading (Jordan's)"),
    // St Helens and Gresham, OR: formovietickets chains columbiatheatre vs mthood
    ("Columbia St Helens", "Mt Hood Theatre Gresham"),
    // State Theatres in Boscobel and Dodgeville, WI: booking sites 24552 vs 80756
    ("Blaine Theatre Boscobel", "Dodge Theatre"),
    // Wunderland's North Portland (Avalon) and Beaverton houses, one second-run slate
    ("Avalon Theatre Portland", "Beaverton Wunderland"),
    // One Illinois/Iowa operator's small towns: internet-ticketing FOXFOR, MAJCAN, TAYTAY
    ("Fox Theatre Fort Madison", "Majestic Theatre of Canton"),
    ("Fox Theatre Fort Madison", "Taylorville Cinema"),
    ("Majestic Theatre of Canton", "Taylorville Cinema"),
    // Three Rau's Entertainment, Shenandoah and Le Mars IA: ticket sites 00001-00002 vs 00001-00003
    ("Legacy Theatre Shenandoah", "Royal 3 Cinema Le Mars"),
    // RMC Stadium, Jacksonville and Waterloo IL: formovietickets rtn 39924 vs 14446
    ("RMC Jacksonville", "RMC Waterloo Cinema"),
    // Two small-town twins 500 miles apart, East Jamestown TN and Laurinburg NC: Flicks venues
    // castle-twin-jamestown vs cinema-laurinburg, 21 vs 22 showtimes of the same three wide
    // releases on different day calendars (checked 2026-09-25). Listed by hand because Laurinburg
    // carries no booking links, so the census cannot tell the two apart by them.
    ("Castle Twin Jamestown", "Cinema Laurinburg"),
  )

  /** Names in [[byName]] the roster no longer holds — a regeneration renamed or dropped the
   *  venue. Their pairs are left out rather than failing the worker's load; the detector may
   *  then flag that pair again, and `CopiedFeedDetectorSpec` fails until the entry is fixed. */
  private val resolved: (Set[Set[Cinema]], Seq[String]) = resolve(byName, Cinema.byDisplayName.get(_))
  val unresolved: Seq[String] = resolved._2

  /** What to tell an operator of `names` on no roster (none when every name resolved): said at the worker's boot, when
   *  [[CopiedFeedDetector.start]] arms the detector reading these pairs -- never while this object loads (CLAUDE.md, "No IO at
   *  construction"). */
  def unresolvedNote(names: Seq[String] = unresolved): Option[String] =
    Option.when(names.nonEmpty)(s"DistinctVenuePairs: ${names.size} venue name(s) on no roster, their pairs ignored: ${names.mkString(", ")}")

  val all: Set[Set[Cinema]] = cased ++ resolved._1

  def contains(a: Cinema, b: Cinema): Boolean =
    all(Set(a, b))

  /** Each named pair whose venues `lookup` finds, and every name it does not. */
  private[services] def resolve(named: Seq[(String, String)], lookup: String => Option[Cinema]): (Set[Set[Cinema]], Seq[String]) = {
    val pairs   = named.flatMap { case (a, b) => for (x <- lookup(a); y <- lookup(b)) yield Set(x, y) }.toSet
    val missing = named.flatMap { case (a, b) => Seq(a, b) }.distinct.filter(lookup(_).isEmpty)
    (pairs, missing)
  }
}
