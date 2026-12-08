# Germany (Filmstarts) — full cinema roster

Harvested + geocoded roster of **all German cinemas** on filmstarts.de, and the
source the shipped German model is generated FROM. Germany has been live at
`showtimes.cc/de` for some time: this is the input to `GermanRosterData` (the `generated/de-roster/` tables)
(see "Adding venues and regenerating" below).

## Contents

- **`venues.json`** — every Filmstarts venue harvested, one per line:
  `{ theaterId, name, city, displayName }` — and, since 2026-10-11, the venues
  only Cineamo or kinoheld list, with the `feed` that found them in place of a
  `theaterId` (see "Adding venues" below). `city` is the town Filmstarts files
  it under; `displayName` is the wire key and globally unique (chain-name
  collisions disambiguated with `(City)`). The roster is this less `retired.json`.
- **`pages.json`** — which listing page each venue is on (`build_pages.py`, below):
  **436 pages** over 1,515 cinemas — 74 major cities, 42 towns of three or more
  venues, 203 clusters of small towns, and 117 one- or two-venue towns with no
  neighbour to cluster with. Each page:
  `{ slug, kind, name, anchor, bundesland, qualifiedSlug, lat, lon, towns, cinemas }`.
  `retired` maps every slug that was a page and is not any more to the page
  holding the town it was named after — or, when that town has no venue left, the
  page now holding most of its venues (the 19 regions of 2026-10 that left no
  town page under their own slug: `/vechta/` → Cloppenburg, whose cluster holds
  Vechta; `/sigmaringen/`, whose cinema closed, → Tuttlingen).
- `city-coords.json` — each Filmstarts city → GeoNames lat/lon, population and
  admin1 (`scripts/geocode_cities.py`). The gazetteer `build_pages.py` reads,
  corrected by its `TOWN_COORDS`.
- `theaters-raw.json` — the raw flat harvest (1,534 theaters).
- **`retired.json`** — venues this country has retired (closed, duplicate, not-a-cinema or
  feedless), keyed by Filmstarts `theaterId`, each with its reason, date and evidence. The
  build drops them, so a re-harvest cannot bring one back, and `CountrySpec`
  fails if one is rostered anyway. To retire a venue, add it here and regenerate;
  to bring one back, delete its entry. Entries also arrive by PR: the worker's daily
  closure sweep (`ClosureSweep`) starts `.github/workflows/retire-venues.yml` for a
  venue confirmed closed, which re-checks it live, rebuilds the pages and roster,
  and opens the PR adding it here. A page left with no venue redirects to the
  page nearest it.
- **`kinoprogramm.json`** — each venue's kinoprogramm.com page, `{ theaterId: path }`:
  its showtime FALLBACK behind Filmstarts (`KinoprogrammClient`, served once a
  venue's Filmstarts scrape has failed three separate runs). 1,132 of 1,515 venues
  (2026-09-27); `kinoprogramm-unmatched.json` lists the rest with their best
  candidate. Produced by `scripts/harvest_kinoprogramm.py` (precision first: a
  candidate must name the roster city in its address AND sit within 25 km of it,
  so a same-named town elsewhere cannot match; open-air screens never match a
  regular cinema). Rerun it after a re-harvest, then `generate_roster.py`, which
  carries the path into `GermanRosterData`. The fallback is keyed by venue, not by
  page, so a re-cluster leaves it alone.
- **`venue-sources.json`** — which source serves each venue, and the measurement
  that chose it (`scripts/harvest_sources.py`, below): every venue's handle in each
  source, its shows there over the next fortnight and its whole horizon, its primary
  and its fallback chain; `summary` holds the country-wide split.
  `scripts/generate_sources.py` turns it into `geodata/src/main/resources/generated/de-sources/feeds.tsv` (read by `GermanSourcesData`).
- **`feed-mirrors.json`** — the feeds that serve ANOTHER venue's programme, which
  `generate_sources.py` leaves out of the venue's chain (`scripts/feed_mirrors.py`, below).
- `filmstarts-addresses.json` — every rostered venue's address off its Filmstarts
  page, and `filmstarts-sweep.json` — the live Filmstarts venues the roster lacks,
  both from `scripts/sweep_filmstarts_ids.py` (below).
- `scripts/` — the reproducible pipeline.

## The pages

A German page used to be a REGION — every venue within ~35 km of a hub city, so
`/koeln/` listed Düsseldorf and Bonn and `/berlin/` listed Potsdam. Since 2026-10
it is the rule Poland and Spain use (`data/scripts/town_pages.py`), with Germany's
parameters in `scripts/build_pages.py`:

1. A **major city** — a municipality of 100,000 people or more — lists only the
   venues inside it.
2. Any other town with **3+ venues** is a page of its own.
3. The rest — 1- and 2-venue towns only — **cluster**: a 2-venue town takes the
   1- and 2-venue towns within **10 km**; the 1-venue towns left cluster within
   **20 km** of the biggest of them; a town still alone joins the nearest cluster
   within **30 km**. Tighter than Poland's 10/25/35: at those radii Germany's dense
   villages chain into clusters 66 km across. At 10/20/30 no cinema is more than
   46 km from the town its page is named after (Werder, on Oranienburg's page),
   and 95% are within 22 km.

A cluster is named after its anchor — most venues, then most people — as
"Bayreuth und Umgebung" ("in Bayreuth und Umgebung"; the phrase is `RosterPage`'s, with `GermanRoster.style`).
Slugs spell umlauts out (`muenster`) and are Germany's own — `/de/potsdam/` is
Potsdam whatever the US has; a page's Land-qualified slug 301s to it. The picker
groups pages by the anchor's Bundesland, read off its coordinates.

Towns are Filmstarts' cities, with two corrections in `build_pages.py`:

- **`TOWN_ALIASES`** — second spellings of one town (`Frankfurt` / `Frankfurt am
  Main`, `Freiburg im Breisgau` / `Freiburg`) and districts Filmstarts names on
  their own (`Kalk` is Köln, `Altona` Hamburg, `Regionalverband Saarbrücken` the
  Residenz's Völklingen). An alias between two points more than 10 km apart is
  refused. Lohne/Löhne and Sulzbach/Sulzbach-Rosenberg are NOT aliases — they are
  four towns.
- **`TOWN_COORDS`** — towns `city-coords.json` matched to a GeoNames namesake,
  each re-placed from the venue's own Filmstarts address: Lohne (Oldenburg), not
  Löhne; Sulzbach (Taunus), not Sulzbach-Rosenberg; Landau an der Isar, not
  Landau in der Pfalz; Gronau (Leine), Grafenberg, Ebersbach, Hirschberg, Walheim,
  Buckow and Taufkirchen (Vils) likewise. Found by comparing each town's GeoNames
  Land with the Filmstarts lander page its venue was crawled under, and reading
  the postal code of every mismatch.

The build is a **drift guard** too: it refuses a town placed more than 60 km from
the page its venues were on before — the shape a gazetteer namesake takes — unless
the town is pinned in `TOWN_COORDS`.

## Adding venues and regenerating

1. Append the venues to `venues.json` (theaterId, name, Filmstarts city,
   displayName). A city not yet in `city-coords.json` stops the build: geocode it
   (`scripts/geocode_cities.py`, or add the GeoNames row by hand) — and check it is
   the right namesake.

   The venues `harvest_sources.py` finds are added by
   `scripts/add_found_venues.py <GeoNames DE.txt>`: every found venue whose primary
   lists 3+ shows in the fortnight, its town read off its coordinates (new towns join
   `city-coords.json`). A venue Filmstarts does not list has no `theaterId`; its
   `feed` ("cineamo:997", "kinoheld:2417") is its key instead — in the roster, in
   `retired.json` and in `venue-sources.json`. Then re-run `harvest_sources.py` (it
   marks them rostered) and `generate_sources.py` with the steps below. On 2026-10-11
   that added 64 venues and 22 pages: 34 Filmstarts venues the id sweep found
   (Bochum's six, Aachen's five, Solingen, Siegen, Gießen…) and 30 only Cineamo or
   kinoheld list (Cineplex Hamm, Kinopolis Bad Homburg, Aachen's Raststätte…).
   Each of the found pairs it could not decide was checked by hand (`DECIDED`,
   `SAME_VENUE`, `NOT_A_VENUE` in `harvest_sources.py`, `TOWN_OF` in
   `add_found_venues.py`).
2. Rebuild and regenerate:

   ```
   python3 data/germany/scripts/build_pages.py
   python3 data/germany/scripts/build_pages_test.py
   python3 data/germany/scripts/generate_roster.py
   ```

   then regenerate the apps' seeds (`sbt "web/Test/runMain tools.CatalogSeed"`; `CatalogSeedSpec` only compares) and run the
   `OgCardAssetsSpec`, which lists any new page as awaiting its first share card.

`generate_roster.py` emits the tab-separated tables under `geodata/src/main/resources/generated/de-roster/`
(pages, cinemas, retired, seasonal; read by `GermanRosterData`) — the rows `models.GermanRoster` materialises into `RosterPage` cities and
`GermanCinema` venues. It refuses a duplicate `displayName` and a venue on no page
or two. `scripts/ci/generated-artefacts-drift.sh` re-runs both scripts in CI, so a
`pages.json` or roster that disagrees with its inputs fails the build.

## Which source serves a venue

Four sources list German programmes, each incompletely: **Filmstarts** (where the
roster came from) stops at the end of the programme week — Wednesday — and its
directory never links whole cities; **Cineamo** (`CineamoClient`, ~1,300 venues)
and **kinoheld.de** (`KinoheldClient`, ~2,150, many ticketing-only) list months
ahead; **kinoprogramm.com** (`KinoprogrammClient`) mirrors Filmstarts' window.

`scripts/harvest_sources.py` measures them per venue and records the choice in
`venue-sources.json`:

1. Cineamo's and kinoheld's German venues with an upcoming show (open-air and
   drive-in screens and sex cinemas left out, `scripts/venue_filters.py`); a
   kinoheld and a Cineamo venue within 300 m whose names agree are one venue.
2. Each is matched to a Filmstarts venue by address (`filmstarts-addresses.json`;
   one address holding two venues is decided by name, and an open-air screen
   never takes its cinema's address), else by name in the same town or postcode,
   else as a chain's only branch there. The pairs it cannot decide were checked by
   hand and their verdicts kept in the script (`DECIDED`). The rest are NEW.
3. Every source a venue has is counted over the 14 days from tomorrow and over
   its whole horizon (Filmstarts as showtimes.cc/de serves the roster that day).
4. The **primary** is the most complete source; a near-tie (within 10%, at least
   2 shows) stays with the earlier of Filmstarts, Cineamo, kinoheld,
   kinoprogramm.com, so a venue does not change source over one show. The others
   are its **fallback chain**, most complete first: `ScrapeWiring` hands the venue
   to the first of them still listing a showtime once its primary has failed or
   come back empty three runs running (`FirstAnsweringScraper` inside
   `SourceFallbackScraper`). A venue with no row keeps Filmstarts, then its
   kinoprogramm.com page.
5. A venue whose primary is Cineamo and whose chain holds kinoheld also reads
   kinoheld on every scrape, for FACTS only: a showing Cineamo bills bare (its
   film unlinked: no year, runtime, director) takes the year, runtime, director,
   countries, original title and film page of kinoheld's show of the same
   screening — same start time, same billed words, a year the venue bills
   agreeing, and an entry kinoheld dates (a venue's own undated entry carries
   credits kinoheld guessed by name) (`SecondFeedFacts`, wired in
   `CinemaScraperCatalog.germanPrimary`). 700 of the 1,184 venues with a row.

**The design is the per-venue choice, measured 2026-10-11** (1,142 rostered venues
with a show). The rule set beforehand: make Cineamo every venue's default primary,
Filmstarts its fallback, only if Cineamo were the most complete source at ≥ 90% of
them AND the venues only Filmstarts lists were few or mostly closed/seasonal.

| most complete at | venues |
|---|---|
| Cineamo | 765 (67.0%) |
| Filmstarts | 200 |
| kinoheld | 162 |
| kinoprogramm.com | 15 |

and 82 venues list shows on Filmstarts that Cineamo has no upcoming show for —
1,115 shows in the fortnight, only 6 of them seasonal (drive-ins, a tent cinema).
Neither condition held, so each venue keeps its own measured primary: of the 1,515
venues rostered before, Cineamo 719, Filmstarts 708, kinoheld 82, kinoprogramm.com 6.
`harvest_sources_test.py` pins the split's two numbers against the rule.

A few open venues are on none of the four: a house that sells its own tickets and
publishes a dated programme only on its own site. Those sites are kept by hand in
`harvest_sources.py`'s `OWN_SITES` — the site's kind, its page — and lead the venue's
chain as `ownSite`, the measured order behind them (2026-10-12: Steinhaus Bautzen's
Wix events list, `WixEventsClient`; Rex Schifferstadt's week tables,
`RexSchifferstadtClient`). A new kind needs its client, a `GermanFeed` case and a line
in `generate_sources.py`. Checked and left out the same day: kinofans.com (its
weekly page ties no showtime to a day), Lichtspiele Sassnitz (a monthly text page that
mixes in screenings in Sellin), and the Cineweb sites of Wittingen, Einbeck and
Überlingen (Wittingen lists nothing, Einbeck's is the rostered Welt-Theater's, and
Überlingen's is Cinegreth's programme under one "Kinos Überlingen" name).

Rerun it — `python3 data/germany/scripts/harvest_sources.py`, then
`generate_sources.py` — to re-measure; a near-tie never flips a venue, a real gain does.

**A feed can be another venue's programme.** kinoheld's "Filmwelt Grünstadt" (695) listed
Luxor Filmpalast Heidelberg's shows, each booking `ticket-cloud.de/Luxor-Heidelberg/Show/<id>`;
the harvest matched kinoheld's "CinemaxX Hannover - Raschplatz" to Kino am Raschplatz. Counted,
such a copy is the more complete source, so the harvest made it the venue's primary: the venue
showed the other cinema's programme, every screening counted at two venues (the identity
model's venue counts and rivals with it), and its own programme went unserved.
`scripts/feed_mirrors.py` finds them off the prod mirror's served scrapes: two venues whose feeds
share at least 90% of each one's booking URLs serve one programme, owned by the venue the URLs
name (its name's or town's words: the tenant "Luxor-Heidelberg", the chain host `cinemaxx.de`);
a pair they name alike was checked by hand (its `DECIDED`). The copy goes to `feed-mirrors.json`
and stays there; `generate_sources.py` serves the venue from its next feed, and refuses a venue
the copies leave feedless -- the other venue listed twice, for `retired.json`. On the mirror of
2026-11-06: five copies (Grünstadt, Kino am Raschplatz, the Adria, Lippstadt's kinoheld entry
serving Cineplex Germering's tenant 359, kinoheld's "Kino in Dorfen" = sKino, retired), and,
below the bar, houses of one operator sharing a booking system (Citydome / Kinopolis Darmstadt,
the Filmhaus-Huber houses) and Ludwigsburg's two houses, which Cineamo both gives their joint
programme (kept: neither feed says which house a show is in). Rerun it after a harvest:

```
scripts/local-mirror/freshness de && python3 data/germany/scripts/feed_mirrors.py
python3 data/germany/scripts/generate_sources.py
```

## How the harvest was produced

1. **Crawl** (`scripts/crawl_de_full.py`, reusing `crawl_filmstarts.py`) — the
   filmstarts.de `/kinoprogramm/` directory: all 16 Bundesländer → cities →
   theaters, extracting each `theaterId` (the id `WebediaShowtimesClient` scrapes
   via `theater-<id>`). filmstarts hard rate-limits (429) a direct bulk crawl, so
   this routes through the **Decodo residential proxy** (`DECODO_PROXY_*`) — the
   same proxy the prod worker already uses for filmstarts. NRW needs special
   handling (its lander page 1 is a link-less shell; real content starts at
   `?page=2`, and its big cities — Köln/Düsseldorf/Dortmund — are only on the
   homepage-featured list, not the lander sub-pages).
2. **Geocode** (`scripts/geocode_cities.py`) — 900/900 cities matched via the bulk
   GeoNames `DE.txt` dump (no live Nominatim needed).
3. **Pages** (`scripts/build_pages.py`) — above. Until 2026-10 a greedy 35 km
   hub clustering made 158 regions instead; its venues are `venues.json` now.
4. **Id sweep** (`scripts/sweep_filmstarts_ids.py`, 2026-10-11) — the crawl only
   reaches cities a Bundesland page links, and Bochum, Aachen, Solingen, Siegen,
   Gießen… are linked from nowhere. Every venue page answers by id, so the sweep
   reads `A0001`–`A2999` and every rostered id: 35 live venues the roster lacked
   (`filmstarts-sweep.json`), and the address of 1,479 rostered ones. 36 rostered
   ids answered 404 — candidates for `retired.json`. Direct, at 2 workers and
   0.6 req/s: at 2 req/s Filmstarts blocked the sweep for minutes after ~430 pages.

## What consumes this

All of it: the roster model (`RosterPlace` / `RosterPage` / `GermanCinema`), the scrape catalog's
filmstarts entries (keyed by page slug) and kinoprogramm.com fallbacks (keyed by
venue), `Country.Germany` (`showtimes.cc/de`), the apps via `/api/catalog` — which
carries each page's Bundesland as its `region`, so the two-step pick works there
too — and the page snapshots.

## Seasonal venues

Open-air, summer and drive-in screens are marked seasonal by name when the roster is
generated (`data/scripts/seasonal_venues.py`, written to the roster's
`seasonal.tsv`); a matching name that screens all year goes in its `NOT_SEASONAL` with the
evidence. Off the country's typical season (`models.SeasonWindow`) such a venue is kept
out of the dead-venue pages, the content census and the closure sweep, and still scraped.
