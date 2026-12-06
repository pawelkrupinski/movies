# UK venues and pages

Every UK venue (~840) is declared once, in `roster.json`, and everything a page
needs beside that lives here too:

```
roster.json   each venue: its Scala name, display name (the wire key its slots are stored
              under — never change one lightly), pill name, flicks.co.uk slug and primary
              source, grouped in scrape order (data/uk/scripts/uk_roster.py says what a row holds)
venues.json   each venue's postal town (off its Flicks address) and coordinates
towns.json    the town each venue is in: GeoNames centre, population, county, island
pages.json    which page lists each venue, and where every retired slug now goes
```

and is generated into tab-separated tables under `geodata/src/main/resources/generated/`:
`uk-roster/venues.tsv` (read by `models.UkRoster`: a venue per row, keyed on its row's
`object`, so code names a venue as `UkRoster("ActOneActon")`), `uk-sources/sources.tsv`
(`services.cinemas.uk.UkSourcesData`: each venue's scraper and Flicks fallback),
`uk-pages/` (`models.UkPages`: the pages) and `venue-towns.tsv` (`models.VenueTowns`: the
town each venue's address names).

A venue is added, renamed or re-sourced by editing its `roster.json` row —
`["savoy", "<dll base>"]`, `["spektrix", "<client>", "<building>"]` (the building is its performances' own attribute, else the building of the plan each is booked in: On Fife),
`["admitOnePanels", "<site page URL>"]` / `["admitOneSchedule", "<site page URL>"]` (Admit One venue sites: one page is the
venue's whole programme), `["glitterfish", "<venue site origin>"]` (The Light / Parkway sites: one miniguide script is the
venue's whole programme), `["admitOneAdvance", "<site /whatson URL>"]` (a Reel Admit One site: its what's-on window, its
advance-bookings page and the event page of each film that page cuts short), `["curzon", "<Vista ocapi site id>"]` (Curzon's `digital-api.curzon.com/ocapi/v1/sites`: `SOH1` Soho; Odeon's `["odeon", "<site id>"]` is the same API), `["admitOneAllFilms", "<site /whatson/all URL>"]` (an Admit One site whose home page shows only the next days: its `/whatson/all` page is a card per film with every day), `["admitOneLatinPanels", "<site /whatson URL>"]` (Orion Cinemas: a panel a day, windows-1252 pages), `["admitOneTimes", "<site /whatson/all URL>"]` (the older Admit One markup: a times table a film) and `["reelJacro", "<venue origin>"]` (a Reel
Jacro site: its what's-on window, its coming-soon page and the film page of each film that may run past the window),
`["jacroSite", "<venue home URL>"]` (a cinema on its own Jacro-plugin site: its plugin full schedule and the page of each film; the home page's own film links when the plugin answers an error),
`["taposProgramme", "<venue origin>"]` (a venue on Tapos's own cinema site template: its three programme pages and the page of each film with screenings on sale), `["gwynHall", "<site origin>"]` (Gwyn Hall: its events plugin's REST list, one request), `["lewesDepot", "<site origin>"]` (the Depot, Lewes: its listings and each film's page), `["holyheadCinema", "<site origin>"]` (the Empire Holyhead: its listing pages and each film's page), `["bridlingtonForum", "<site origin>"]` (the Forum Bridlington: its cinema page, the Internet Ticketing start page and each film's page), `["eventsCalendarCinema", "<site origin with its WordPress path>"[, "<event category>"]]` (a cinema on a WordPress Events Calendar: its REST list of events, 50 a page, of one event category when the calendar is a town's or a theatre's whole one), `["tivoliWimborne", "<origin>"]`, `["whitbyPavilion", "<origin>"]`, `["uppCinema", "<origin>"]`, `["northamptonFilmhouse", "<origin>"]` and `["gulbenkian", "<origin>"]` (five venues whose own sites only they use, each read by a client built for it: its listing page and the page of each film or event), `["gatsbyBoxOffice", "<site origin>", "<theater id>"]` (an independent cinema on Webedia's Gatsby box office, the platform Cineworld, Showcase and Everyman run on: its catalogue, its schedule over the whole horizon and its films' details), `["qftBelfast", "<site origin>"]` (Queen's Film Theatre Belfast: its all-films page and each film's page, which lists every day), `["admitOneDetails", "<site origin>"]` (the newer Admit One site template: its home page's films and each film's details page, which lists every day), `["veeziSessions", "<Veezi origin>", "<site tokens, comma-separated>"]` (a venue on Veezi's sessions pages: one request a site token), `["spektrixCinema", "<client>"]` (a Spektrix client that sells one cinema and nothing else: every event is a film), `["ticketsolveLayout", "<client>", "<seating layout>"]` (a Ticketsolve client that files its films under no category: the shows booked in the screen's layout),
`["omniplex", "<venue page URL>"]` (an Omniplex venue's page on omniplexcinemas.co.uk: one request for its calendar, one more
for each other day it has screenings on), `["kinoDigital", "<venue page URL>"]` (Kino Digital: the films, sessions and CMS config API behind the venue's page, three requests), `["stamfordArts", "<site origin>"]` (Stamford Arts Centre: its cinema listing's pages and the page of each film), `["capitolHorsham", "<site origin>"]` (The Capitol Horsham: its events API and the page of each screening event), `["diaryProgramme", "<site origin>"]` (a venue on the Diary programme software, Star and Shadow Newcastle and the Cube Bristol: its film view and the page of each event), `["wixEventsCinema", "<site origin>"]` (a cinema on a Wix Events list: the home page's events data, one request), `["wooCommerceCinema", "<site origin>"]` (a cinema selling each screening as a WooCommerce product: the WordPress REST API's film products, two requests), `["fullarton", "<site origin>"]` (The Fullarton Castle Douglas: its home page is the programme), `["squarespaceCinema", "<site origin>", "<events collection path>"]` (a cinema on a Squarespace events collection: its `?format=json`, one request), `["leighFilmFactory", "<site origin>"]` (Leigh Film Factory: its box office pages and each film's page), `["sherborneCinema", "<site origin>"]` (Sherborne Cinema Gloucester: its programme and film-info pages), `["saffronScreen", "<site origin>"]` (Saffron Screen: its WordPress screening and film collections), `["castleCinema", "<site origin>"]` (a Castle Cinema venue's calendar page, every performance in one request, and each film's page for its details), `["sjtScarborough", "<site origin>"]` (the Stephen Joseph Theatre's events page and each film event's page), `["electricCinema", "<cinema id>", "<site origin>"]` (an Electric Cinema venue: the chain's one data file, which holds both venues, read for the given cinema id), `["peckhamplex", "<site origin>"]` (Peckhamplex: its by-dates API and home page), `["nickelLondon", "<site origin>"]` (The Nickel: its home page lists every screening), `["imc", "<schedule URL>"]` (IMC Cinemas: the venue's full-schedule page on imc.ie, one request), `["cinesync", "<venue origin>"]` (a CINEsync site: its sitemap and the JSON-LD of each film page,
which lists every screening of the film),
`["scottCinemas", "<venue origin>"]` (a Scott Cinemas site: its `/nowshowing` page's "All Films / Advance Booking" panel is the venue's whole programme),
`["wtwCinemas", "<venue base URL>"]` (a WTW Cinemas site: its cinema id, then the plugin's full-schedule answer, one request for every film and day) `["indy", "<site id>", "<venue site origin>"]` (an Indy Systems venue: one request for its days, one for all their showings) and the rest name
its own-site client — and rerunning `generate_roster.py`, which refuses a duplicate
object, display name or slug, an unknown source, and a venue on no page.

**flicks.co.uk is not scraped** (the owner, 2026-12-03: it has 403'd every route since
2026-12-02). A row with no `primary` was scraped off Flicks alone: it stays, with its stored listings,
but is not scraped (`RetiredSourceScraper`) until it gets an own-site client; no own-site
venue falls back to Flicks. The `flicks` slug stays as the address source below.

## Re-harvesting

```
python3 data/uk/scripts/harvest_towns.py --sync   # only the venues venues.json lacks
python3 data/uk/scripts/harvest_towns_test.py
python3 data/scripts/generate_venue_towns.py      # -> geodata/src/main/resources/generated/venue-towns.tsv
curl -sO https://download.geonames.org/export/dump/cities1000.zip && unzip cities1000.zip
python3 data/uk/scripts/geocode_towns.py cities1000.txt   # -> towns.json
python3 data/uk/scripts/build_pages.py                    # -> pages.json
python3 data/uk/scripts/generate_roster.py                # -> generated/uk-{roster,sources,pages} + the apps' lists
python3 data/uk/scripts/geocode_towns_test.py
python3 data/uk/scripts/build_pages_test.py
```

`harvest_towns.py` reads its venue list off `roster.json`: every venue's `flicks`
slug, whether Flicks is its primary or only its fallback. A venue Flicks does not list at all (The Old Court, Windsor,
scraped off its own site) is entered by hand with `"flicksSlug": null`, and every
sweep keeps it. `--reparse` re-derives every town from the stored addresses with
no network — what to run after changing the parser.

Flicks throttles by STALLING rather than by returning 429, and plateaus at
3-5 req/s however many workers you point at it, so the sweep runs 3 workers
paced at ~2 req/s and takes a few minutes. Do not raise it.

## Why the town parser is trusted

Flicks gives a free-text postal address, not a town field. `town_of` takes the
town off whichever part carries the POSTCODE, which is the only marker that
survives all three shapes a UK address ends in — including
`…, Speke Road, L24 8QB, Speke, Merseyside`, where the last part is a county
and the obvious "take the last part" rule answers "Merseyside". A county or an
island after the town is walked past (`COUNTIES`: "Paradise Place, Goole, East
Riding of Yorkshire" is Goole).

That rule is scored, not assumed: `harvest_towns_test.py` runs it against the
87 UK venues in the recorded Cineworld fixture, which carry the chain's OWN
`addressInfo.city` alongside the address. It has to agree on every one.

## From a postal town to a town

A postal town is a sorting office's, not always the town a venue is in.
`geocode_towns.py` matches each to a GeoNames place (`cities1000.txt`, GB plus
the Isle of Man, Jersey and Guernsey), and is reviewed rather than permissive —
a name it cannot place stops the run:

- **Spelling** (`ALIASES`): Flicks' "Hull" is GeoNames' Kingston upon Hull,
  "Leamington Spa" Royal Leamington Spa. A page shows the name a visitor uses
  (`DISPLAY_NAMES`: Hull, Londonderry, Bishop's Stortford).
- **Greater London is London.** Its boroughs' postal towns — Croydon, Romford,
  Kingston, Harrow — are London, as New York's boroughs are New York City.
- **A venue its address misnames** (`VENUE_TOWNS`, one reviewed line each): a
  neighbourhood Flicks files it under (Hampstead and Maida Vale are London), a
  postal town 30 km off (Hay-on-Wye's bookshop is "Hereford"), an island's name
  for its town (Jersey is St Helier).
- **A postal town past its council's edge.** A venue more than 8 km from the
  town its address names, beside (3 km) a place in another council area, is in
  that area's biggest town nearby: Cumbernauld's Lanternhouse ("Glasgow G67") is
  Cumbernauld, Pocklington's arts centre ("York YO42") Pocklington, the NEC
  ("Birmingham") Solihull. `MISPLACED` exempts a venue harvested at the wrong
  coordinates (Odeon Rochdale, at Bolton's).
- **Towns GeoNames lacks** (`OWN_TOWNS`: Beeston, Cromarty, Crosby, Wellington
  in Somerset) are centred on their venues, with no population.
- **A town is its name AND its county.** Newport (Isle of Wight) and Newport
  (Gwent), 102 km apart, are two towns; so are the two Bangors and the two
  Wellingtons.

Each town carries its NATION and its picker COUNTY (England's ceremonial
counties, Wales' preserved counties, Scotland's councils grouped the way the
Flicks regions grouped them, Northern Ireland's councils) and its LANDMASS — the
island it is on.

## Which page a venue is on

Until 2026-10 a UK page was one of 76 Flicks REGIONS, filed by hand — mostly a
county, so `/west-yorkshire/` listed Leeds, Bradford and Ilkley, and the
Highlands and Islands reached 285 km from Inverness to Lerwick. Pages are now
the rule Poland, Spain, Germany and the US share (`data/scripts/town_pages.py`),
with Poland's and Spain's radii, since British towns are close together:

1. A town of 100,000+ (GeoNames' figure) is a MAJOR page with only its own
   venues.
2. Any other town with 3+ venues is a page of its own.
3. 1-2 venue towns cluster: a 2-venue town takes those within 10 km, 1-venue
   towns cluster within 25 km, a town left alone joins a cluster within 35 km.
   A cluster is named after its biggest town ("Epsom area").
4. **No venue is more than 40 km from the town its page is named after**
   (`Rules.max_reach_km`). The radii are centre to centre, and a venue can sit
   well out from its town's centre; the three that would have been further
   (Bala, Malton, Woodbridge) were clustered again or stand alone.
5. **No cluster crosses water.** The Isle of Wight, Bute, Orkney, Shetland, the
   Western Isles, the Crown Dependencies and Northern Ireland are each their own
   landmass: Ryde is 11 km from Portsmouth across the Solent.

264 pages (88 major, 75 town, 101 cluster), 60 with one cinema; a page's furthest
venue is a median 4 km from its namesake, p95 26 km, at most 35 km.
`build_pages_test.py` and `UkPagesSpec` hold the 40 km cap over the generated
pages.

**One conurbation, many majors.** Postal towns cut a conurbation into its
boroughs' towns, and they stay separate pages: Manchester, Salford, Stockport,
Oldham, Bolton and Wigan; Birmingham, Wolverhampton, Dudley, Walsall, West
Bromwich, Solihull and Sutton Coldfield. That is how Poland keeps Katowice,
Sosnowiec and Gliwice and Germany Essen and Bochum: each is a town people name,
its venues are its own, and a page of all of Greater Manchester is the county
page this replaced. Greater London is the one exception, because it is one city
(above). The old rule's merges (Dudley and Sandwell into Birmingham,
Lanarkshire into Glasgow) are gone with it: `/dudley/` is Dudley's page again.

## Slugs

A slug names one town within the UK: every country owns its own slugs, so
`/uk/york/` is York and `/us/york/` York, Pennsylvania. Where another UK page has
the name, a page is qualified with its county:

- a slug a UK page had before keeps meaning its town (`town_pages.reserve`);
- of two UK towns of one name the more populous takes the bare slug (`/bangor/`
  is County Down's, Gwynedd's `/bangor-gwynedd/`).

A town a page covers that is not a page itself (`/uk/ilkley/`), and a page's
county-qualified slug (`/uk/york-north-yorkshire/`), 301 to the page.

Every one of the 79 old slugs (the 76 regions and the three merged ones) still
answers: as a page where its town is one (`/manchester/`, `/dudley/`), else as a
301 (`Country.renamedSlugs`) to the page holding its namesake town (`/antrim/` → the
Lisburn area, Antrim's cluster), else to the page holding most of its venues
(`/west-yorkshire/` → Leeds).
