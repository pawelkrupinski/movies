# UK cinema discovery

Weekly job naming the UK cinemas OpenStreetMap maps that we do not list. Run by
[`.github/workflows/discover-cinemas.yml`](../../.github/workflows/discover-cinemas.yml) every Monday 14:00 UTC (and on
`workflow_dispatch`). It replaced the read of flicks.co.uk's sitemap, retired on 2026-12-03
(`docs/scrape-source-policy.md`).

1. The workflow downloads Geofabrik's extracts (United Kingdom 2.3 GB, Isle of Man, Guernsey and Jersey) and filters
   them to `amenity=cinema` with osmium.
2. `discover.py` drops every cinema that is one of `data/uk/venues.json`'s: a venue of ours within 150 m, or within
   1.5 km under a shared telling word. It does not see a second branch of a chain within 1.5 km of the first.
3. What is left is looked up in [`reviewed.tsv`](reviewed.tsv). One with no row there is **new**: the run stays green and
   the owner-assigned issue names it until it has a row. The run's summary also lists the backlog (`to-wire`,
   `unchecked`), with each address, coordinates and website.

It reports and wires nothing: a UK venue is scraped off its own site, so a new one needs a client, or its id on a
platform we already read. It does not look for closures.

## Wiring a cinema it found

1. Add its row to `data/uk/roster.json` with a `primary` (`data/uk/README.md`), and its `cinemaObject`, `address`, `lat`
   and `lon` to `data/uk/venues.json`.
2. Run the commands under "Regenerating" in `data/uk/README.md`.
3. Strike its row from `reviewed.tsv`.

## Run locally

```bash
for region in united-kingdom isle-of-man guernsey-jersey; do
  curl -fLO "https://download.geofabrik.de/europe/$region-latest.osm.pbf"
  osmium tags-filter -o "$region.pbf" "$region-latest.osm.pbf" nwr/amenity=cinema
  osmium export -f geojsonseq -x print_record_separator=false --add-unique-id=type_id -o "$region.geojsonseq" "$region.pbf"
done
python3 scripts/discover-cinemas/discover.py --report-path report.md *.geojsonseq
python3 scripts/discover-cinemas/discover_test.py     # no network
```

Data © OpenStreetMap contributors, [ODbL](https://www.openstreetmap.org/copyright).
