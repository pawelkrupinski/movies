package services.titles.rules

import models.Cinema

/** What a venue's title-cleanup rules are filed under (CLAUDE.md, "Typed ids, not strings"): a chain's key, else the
 *  venue's own ([[TitleRuleKey.of]]). */
opaque type TitleRuleKey = String

/** Maps a `Cinema` to the per-client rule key its title-cleanup rules live under.
 *
 *  Per the "per client" model: a chain (Cinema City, Helios, Multikino) is one
 *  scraper serving many venue `Cinema`s, so all its venues share a single key.
 *  A standalone cinema keys on a slug of its own display name.
 *
 *  This is the single source of truth for the mapping — used both when scraping
 *  (to clean the freshly-scraped title) and when re-keying stored records during
 *  a backfill (where only the persisted `Cinema`/`Source` is available, never the
 *  scraper), so it MUST be derivable from the `Cinema` alone. */
object TitleRuleKey {
  def apply(value: String): TitleRuleKey = value
  extension (key: TitleRuleKey) def value: String = key
  given CanEqual[TitleRuleKey, TitleRuleKey] = CanEqual.derived

  def of(cinema: Cinema): TitleRuleKey = of(cinema.displayName)

  // Multi-venue platform clients whose venues don't share a display-name prefix
  // but DO share one scraper (and thus one cleanup rule set).
  private val bokVenues = Set("Kino na Boku", "Kino Głębocka 66")

  def of(displayName: String): TitleRuleKey =
    if displayName.startsWith("Cinema City") then "cinema-city"
    else if displayName.startsWith("Helios") then "helios"
    else if displayName.startsWith("Multikino") then "multikino"
    else if bokVenues.contains(displayName) then "bok"
    // `stable`, never `Slugify.apply`: rules are persisted against this key, so
    // the URL policy's extra folds (ß→ss) would orphan every German venue whose
    // name carries one. See `tools.Slugify`.
    else tools.Slugify.stable(displayName)
}
