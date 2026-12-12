#!/usr/bin/env python3
"""Census of the listings the identity resolver leaves unmatched, read from the local prod mirror (READ-ONLY).

Re-runs docs/investigations/2026-11-01-unmatched-real-films.md on the day's data:

  step 1  unmatched listings and clusters (a cluster is one filmId) per country, by the identity trace's basis
  step 2  the clusters an event title pattern sets aside, and how many of them still sit under a miss basis
  step 3  the hand verdicts' buckets over the other clusters: exact when every cluster is judged, else
          extrapolated from a listing-weighted sample (draw one with --emit-sample)
  step 4  a watch list of titles: matched now (its tmdbId), still unmatched (its basis), or no longer listed

    scripts/unmatched_census.py                              # every country, today, the checked-in data files
    scripts/unmatched_census.py --countries DE,UK --json
    scripts/unmatched_census.py --emit-sample 60 --sample-out /path/sample.tsv   # clusters to judge next
    scripts/unmatched_census.py --dump DIR                   # also keep each country's raw listings (<cc>.json)
    scripts/unmatched_census.py --from-dump DIR              # read those instead of the mirror

Run `scripts/local-mirror/freshness <cc>` first. The data files live in scripts/unmatched-census/:
event-patterns.txt (one case-insensitive regex a line), watch.tsv (country, a listing's exact title, any case) and verdicts.tsv (country,
filmId, title, verdict, cause, tmdbId, note). A verdict is found by filmId, else by the cluster's title, so an
unmatched film's id changing between runs keeps its verdict. Judge new clusters into verdicts.tsv.

Verdicts: real (a TMDB film that should match; `cause` one of CAUSES), double-bill, relay, not-film, not-on-tmdb,
unclear, no-candidate (no TMDB candidate at all, not looked up). Every trace basis other than OwnMatch and
PooledMatch is a miss; the projection-only bases (Event, Withdrawn, ...) are never stored in a trace.
"""
import argparse
import collections
import csv
import datetime
import io
import json
import os
import random
import re
import sys
from typing import Any, Dict, Iterable, List, Mapping, Optional, Pattern, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, 'lib'))
from processes import machine  # noqa: E402
from mongo import mongo_local  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

Json = Dict[str, Any]  # a cluster, a dump, a census result, a verdict row: the census's JSON-shaped records
DATA = os.path.join(HERE, 'unmatched-census')
COUNTRIES = ['PL', 'DE', 'UK', 'US', 'ES']
MATCH_BASES = {'OwnMatch', 'PooledMatch'}
NO_TRACE = 'NoTrace'
VERDICTS = {'real', 'double-bill', 'relay', 'not-film', 'not-on-tmdb', 'unclear', 'no-candidate'}
CAUSES = {'rating-cut', 'banner', 'companion-event', 'learned-veto', 'imdb-only', 'spelling', 'namesake-runner-up',
          'venue-typo', 'local-title', 'festival-veto', 'numbered-instalment', 'other'}
VERDICT_COLUMNS = ['country', 'filmId', 'title', 'verdict', 'cause', 'tmdbId', 'note']


def listing_title(listing_key: str) -> str:
    """A listingKey is `N<NUL>venue<NUL>url<NUL>title` or `P<NUL>venue<NUL>title<NUL>year<NUL>director`."""
    parts = listing_key.split('\0')
    return parts[2] if parts[0] == 'P' else parts[-1]


def query_mirror(mongo: str, country: str, since: str, env: Mapping[str, str], runner: tool_process.Runner) -> Json:
    environment = dict(env, UNMATCHED_CENSUS_DATABASE=mongo_local.mirror_database(country), UNMATCHED_CENSUS_SINCE=since)
    command = [os.path.join(HERE, 'local-mirror', 'mongosh-at.sh'), mongo, '--quiet', '--file',
               os.path.join(DATA, 'query.js')]
    done = runner.capture(tool_process.Command(command, environment))
    if done.code != 0:
        sys.exit('the mirror query for %s exited %d: %s' % (country, done.code, done.stderr.strip()[-400:]))
    return json.loads(done.stdout)


def read_rows(files: Files, path: str) -> List[List[str]]:
    if not path or not files.exists(path):
        return []
    return data_rows(csv.reader(io.StringIO(files.read_text(path), newline=''), delimiter='\t'))


def data_rows(rows: Iterable[List[str]]) -> List[List[str]]:
    """The tab-separated `rows` that carry data: not empty, not blank in the first column, not a `#` comment."""
    return [row for row in rows if row and row[0].strip() and not row[0].startswith('#')]


def read_patterns(files: Files, path: str) -> List[Pattern[str]]:
    if not path:
        return []
    return [re.compile(line.rstrip('\n'), re.I) for line in io.StringIO(files.read_text(path), newline=None) if line.strip() and not line.startswith('#')]


def read_verdicts(files: Files, path: str) -> List[Json]:
    return judged_verdicts(read_rows(files, path), path)


def judged_verdicts(rows: Iterable[List[str]], path: str) -> List[Json]:
    """The verdict rows (the header skipped) of the file at `path`, each checked: a known verdict, and a cause for a
    real film; the process ends on one that is not."""
    verdicts = []
    for row in rows:
        verdict = dict(zip(VERDICT_COLUMNS, row + [''] * (len(VERDICT_COLUMNS) - len(row))))
        if verdict['country'] == 'country':
            continue
        if verdict['verdict'] not in VERDICTS:
            sys.exit('%s: unknown verdict %r for %s (one of %s)' % (path, verdict['verdict'], verdict['filmId'], sorted(VERDICTS)))
        if verdict['verdict'] == 'real' and verdict['cause'] not in CAUSES:
            sys.exit('%s: a real film needs a cause, %r for %s is not one of %s' % (path, verdict['cause'], verdict['filmId'], sorted(CAUSES)))
        verdicts.append(verdict)
    return verdicts


def clusters_of(dump: Json) -> Dict[str, Json]:
    """The unmatched listings grouped by filmId; a cluster's basis is its listings' commonest."""
    clusters: Dict[str, Json] = {}
    for listing in dump['listings']:
        if listing['tmdbId']:
            continue
        cluster = clusters.setdefault(listing['filmId'], {'filmId': listing['filmId'], 'listings': 0, 'showtimes': 0,
                                                          'titles': collections.Counter(), 'bases': collections.Counter(),
                                                          'trace': None})
        trace = listing['trace']
        basis = trace['basis'] if trace else NO_TRACE
        cluster['listings'] += 1
        cluster['showtimes'] += listing['showtimes']
        cluster['titles'][listing_title(listing['listingKey'])] += 1
        cluster['bases'][basis] += 1
        if trace and (cluster['trace'] is None or basis in ('BelowThreshold', 'Vetoed')):
            cluster['trace'] = trace
    for cluster in clusters.values():
        cluster['basis'] = cluster['bases'].most_common(1)[0][0]
        cluster['title'] = cluster['titles'].most_common(1)[0][0]
    return clusters


def verdict_for(country: str, cluster: Json, by_film: Dict[Tuple[str, str], Json], by_title: Dict[Tuple[str, str], Json]) -> Optional[Json]:
    return by_film.get((country, cluster['filmId'])) or by_title.get((country, cluster['title'].casefold()))


def event_tally(clusters: Dict[str, Json], patterns: Sequence[Pattern[str]]) -> Tuple[Dict[str, int], List[Json]]:
    """The clusters naming the event (the patterns), counted and those of them unmatched; the other clusters."""
    events = {'listings': 0, 'clusters': 0, 'under_miss_listings': 0, 'under_miss_clusters': 0}
    others: List[Json] = []
    for cluster in clusters.values():
        if not any(pattern.search(title) for title in cluster['titles'] for pattern in patterns):
            others.append(cluster)
            continue
        events['listings'] += cluster['listings']
        events['clusters'] += 1
        if cluster['basis'] not in MATCH_BASES:
            events['under_miss_listings'] += cluster['listings']
            events['under_miss_clusters'] += 1
    return events, others


def verdict_buckets(judged: List[Json], exhaustive: bool, other_listings: int) -> Dict[str, Json]:
    """The judged clusters by verdict (a real one by its cause), each bucket's listings -- counted when every other
    cluster is judged, else estimated -- and three examples."""
    buckets: Dict[str, Json] = {}
    for cluster in judged:
        verdict = cluster['verdict']
        key = verdict['verdict'] + ('/' + verdict['cause'] if verdict['verdict'] == 'real' else '')
        bucket = buckets.setdefault(key, {'judged_listings': 0, 'judged_clusters': 0, 'examples': []})
        bucket['judged_listings'] += cluster['listings']
        bucket['judged_clusters'] += 1
        bucket['examples'].append((cluster['listings'], cluster['title']))
    for bucket in buckets.values():
        # A listing-weighted sample: a bucket's share of the sampled CLUSTERS estimates its share of the LISTINGS.
        bucket['listings'] = bucket['judged_listings'] if exhaustive else round(bucket['judged_clusters'] / len(judged) * other_listings)
        bucket['examples'] = [title for _, title in sorted(bucket['examples'], reverse=True)[:3]]
    return buckets


def census(country: str, dump: Json, patterns: Sequence[Pattern[str]], verdicts: List[Json], watch: List[Tuple[str, str]]) -> Json:
    by_film = {(verdict['country'], verdict['filmId']): verdict for verdict in verdicts}
    by_title = {(verdict['country'], verdict['title'].casefold()): verdict for verdict in verdicts if verdict['title']}
    clusters = clusters_of(dump)
    events, others = event_tally(clusters, patterns)
    for cluster in others:
        cluster['verdict'] = verdict_for(country, cluster, by_film, by_title)
    return {**cluster_figures(dump, clusters), 'events': events, **verdict_figures(country, dump, others, watch)}


def cluster_figures(dump: Json, clusters: Json) -> Json:
    """The listings and clusters counted, and how each basis decided them."""
    listings_by_basis: collections.Counter[str] = collections.Counter()
    for cluster in clusters.values():
        listings_by_basis.update(cluster['bases'])
    return {
        'listings': sum(cluster['listings'] for cluster in clusters.values()),
        'clusters': len(clusters),
        'all_listings': len(dump['listings']),
        'listings_by_basis': dict(listings_by_basis),
        'clusters_by_basis': dict(collections.Counter(cluster['basis'] for cluster in clusters.values())),
    }


def verdict_figures(country: str, dump: Json, others: List[Json], watch: List[Tuple[str, str]]) -> Json:
    """The clusters that are no event, how many are judged, and the watched titles."""
    judged = [cluster for cluster in others if cluster['verdict']]
    exhaustive = len(judged) == len(others)
    other_listings = sum(cluster['listings'] for cluster in others)
    return {
        'other_listings': other_listings,
        'other_clusters': len(others),
        'judged_clusters': len(judged),
        'judged_listings': sum(cluster['listings'] for cluster in judged),
        'exhaustive': exhaustive,
        'buckets': verdict_buckets(judged, exhaustive, other_listings),
        'watch': watched(country, dump, watch),
        'unjudged': [cluster for cluster in others if not cluster['verdict']],
    }


def watch_state(listing: Json) -> str:
    return 'tmdb %s' % listing['tmdbId'] if listing['tmdbId'] else 'UNMATCHED ' + (listing['trace']['basis'] if listing['trace'] else NO_TRACE)


def watched_title(dump: Json, title: str) -> Json:
    """How the listings billed with the title stand now: [{listed, state}], or 'not listed'."""
    hits: Dict[Tuple[str, str], None] = {}
    for listing in dump['listings']:
        listed = listing_title(listing['listingKey'])
        if title.casefold() == listed.casefold():
            hits[(listed, watch_state(listing))] = None
    return {'title': title, 'now': [{'listed': listed, 'state': state} for listed, state in hits] or 'not listed'}


def watched(country: str, dump: Json, watch: List[Tuple[str, str]]) -> List[Json]:
    return [watched_title(dump, title) for watch_country, title in watch if watch_country == country]


def weighted_sample(unjudged: List[Json], size: int, seed: int) -> List[Json]:
    """Clusters drawn without replacement, each with probability proportional to its listings."""
    generator = random.Random(seed)
    keyed = sorted(unjudged, key=lambda cluster: generator.random() ** (1.0 / cluster['listings']), reverse=True)
    return keyed[:size]


def cluster_table(country_clusters: List[Tuple[str, Json]]) -> List[List[Any]]:
    """The census's cluster table: a header row, then a row for each (country, cluster) with its trace's year, candidates
    and refusals and its first three titles."""
    header = ['country', 'filmId', 'title', 'listings', 'basis', 'year', 'candidates', 'refusals', 'titles']
    rows = []
    for country, cluster in country_clusters:
        trace = cluster['trace'] or {}
        rows.append([country, cluster['filmId'], cluster['title'], cluster['listings'], cluster['basis'],
                     trace.get('year') or '', ' ; '.join(trace.get('candidates') or []),
                     ' | '.join(trace.get('refusals') or []), ' || '.join(list(cluster['titles'])[:3])])
    return [header] + rows


def write_clusters(files: Files, path: str, country_clusters: List[Tuple[str, Json]]) -> None:
    text = io.StringIO(newline='')
    csv.writer(text, delimiter='\t', lineterminator='\n').writerows(cluster_table(country_clusters))
    files.write_text(path, text.getvalue())


def basis_lines(results: Dict[str, Json]) -> List[str]:
    lines: List[str] = []
    for country, result in results.items():
        bases = ', '.join('%s %d' % item for item in sorted(result['listings_by_basis'].items(), key=lambda item: -item[1]))
        lines.append('  %-3s %5d of %6d listings (%4d clusters): %s' % (country, result['listings'], result['all_listings'],
                                                                       result['clusters'], bases))
    return lines


def event_lines(results: Dict[str, Json]) -> List[str]:
    lines = ['', 'STEP 2  events by title pattern (under a miss basis = what the Event basis has yet to take)']
    for country, result in results.items():
        events = result['events']
        lines.append('  %-3s %5d listings (%4d clusters), %d (%d) under a miss basis; %d clusters left to judge'
                     % (country, events['listings'], events['clusters'], events['under_miss_listings'],
                        events['under_miss_clusters'], result['other_clusters']))
    return lines


def bucket_line(key: str, bucket: Json, exhaustive: bool) -> str:
    return '      %-28s %s%5d (%d / %d)  %s' % (key, '' if exhaustive else '~', bucket['listings'], bucket['judged_listings'],
                                               bucket['judged_clusters'], '; '.join(bucket['examples']))


def verdict_lines(results: Dict[str, Json]) -> List[str]:
    lines = ['', 'STEP 3  verdicts over the clusters left: listings (judged listings / judged clusters), examples']
    for country, result in results.items():
        lines.append('  %-3s judged %d of %d clusters (%d of %d listings): %s'
                     % (country, result['judged_clusters'], result['other_clusters'], result['judged_listings'],
                        result['other_listings'], 'exact' if result['exhaustive'] else 'a sample, extrapolated'))
        lines += [bucket_line(key, bucket, result['exhaustive'])
                  for key, bucket in sorted(result['buckets'].items(), key=lambda item: -item[1]['listings'])]
    return lines


def watch_lines(results: Dict[str, Json]) -> List[str]:
    lines = ['', 'STEP 4  watch list']
    for country, result in results.items():
        for entry in result['watch']:
            if entry['now'] == 'not listed':
                lines.append('  %-3s %-45s not listed' % (country, entry['title']))
            else:
                lines += ['  %-3s %-45.45s %s' % (country, hit['listed'], hit['state']) for hit in entry['now']]
    return lines


def render(since: str, results: Dict[str, Json]) -> str:
    lines = ['unmatched census, listings showing on or after %s' % since, '', 'STEP 1  unmatched listings (clusters) by trace basis']
    return '\n'.join(lines + basis_lines(results) + event_lines(results) + verdict_lines(results) + watch_lines(results))


def read_dump(files: Files, arguments: argparse.Namespace, country: str, env: Mapping[str, str], runner: tool_process.Runner) -> Json:
    """The country's listings: the dump file asked for, else the mirror."""
    if not arguments.from_dump:
        return query_mirror(arguments.mongo, country, arguments.since, env, runner)
    return json.loads(files.read_text(os.path.join(arguments.from_dump, country + '.json')))


def write_dump(files: Files, directory: Optional[str], country: str, dump: Json) -> None:
    """The country's listings written to DIR/<cc>.json, when --dump asked."""
    if directory:
        files.write_text(os.path.join(directory, country + '.json'), json.dumps(dump, ensure_ascii=False))


def watched_rows(files: Files, path: str) -> List[Tuple[str, str]]:
    """(country, title) of each watched title of the TSV."""
    return [(row[0].upper(), row[1]) for row in read_rows(files, path) if len(row) > 1 and row[0] != 'country']


def parse_arguments(argv: Optional[Sequence[str]], env: Mapping[str, str], today: datetime.date) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--countries', default=','.join(COUNTRIES))
    parser.add_argument('--since', default=today.isoformat())
    parser.add_argument('--mongo', default=mongo_local.local_mongo_server(env), help='the local prod mirror; :27017 is refused')
    parser.add_argument('--event-patterns', default=os.path.join(DATA, 'event-patterns.txt'))
    parser.add_argument('--watch', default=os.path.join(DATA, 'watch.tsv'))
    parser.add_argument('--verdicts', default=os.path.join(DATA, 'verdicts.tsv'))
    parser.add_argument('--dump', metavar='DIR', help='also write each country\'s raw listings to DIR/<cc>.json')
    parser.add_argument('--from-dump', metavar='DIR', help='read DIR/<cc>.json instead of the mirror')
    parser.add_argument('--emit-unjudged', metavar='FILE', help='every cluster still needing a verdict, as TSV')
    parser.add_argument('--emit-sample', type=int, metavar='N', help='a listing-weighted sample of N unjudged clusters per country')
    parser.add_argument('--sample-out', metavar='FILE', help='where --emit-sample writes (default: stdout)')
    parser.add_argument('--seed', type=int, default=0)
    parser.add_argument('--json', action='store_true')
    return parser.parse_args(argv)


def cluster_files(arguments: argparse.Namespace, results: Dict[str, Json]) -> Tuple[List[Tuple[str, List[Tuple[str, Json]]]], bool]:
    """((path, rows) to write, whether the run ends at stdout's sample): the unjudged clusters (--emit-unjudged) and the
    weighted sample (--emit-sample, to --sample-out or stdout)."""
    files = []
    if arguments.emit_unjudged:
        files.append((arguments.emit_unjudged, [(country, cluster) for country, result in results.items()
                                                for cluster in sorted(result['unjudged'], key=lambda c: -c['listings'])]))
    if arguments.emit_sample:
        files.append((arguments.sample_out or '/dev/stdout', [(country, cluster) for country, result in results.items()
                                                              for cluster in weighted_sample(result['unjudged'], arguments.emit_sample, arguments.seed)]))
    return files, bool(arguments.emit_sample and not arguments.sample_out)


def emit_clusters(files: Files, arguments: argparse.Namespace, results: Dict[str, Json]) -> bool:
    """The unjudged clusters and the sample asked for, as TSV; whether the sample went to stdout, ending the run."""
    wanted, ends_run = cluster_files(arguments, results)
    for path, rows in wanted:
        write_clusters(files, path, rows)
    return ends_run


def dump_of(files: Files, arguments: argparse.Namespace, country: str, env: Mapping[str, str], runner: tool_process.Runner) -> Json:
    """The country's listings, kept under --dump as they are read."""
    dump = read_dump(files, arguments, country, env, runner)
    write_dump(files, arguments.dump, country, dump)
    return dump


def main(argv: Optional[Sequence[str]], env: Mapping[str, str], today: datetime.date, files: Files,
         runner: tool_process.Runner) -> int:
    arguments = parse_arguments(argv, env, today)
    if re.search(r':27017\b', arguments.mongo):
        sys.exit('refusing :27017 (prod); the census reads the local mirror on :28017')
    countries = [country.strip().upper() for country in arguments.countries.split(',') if country.strip()]
    patterns = read_patterns(files, arguments.event_patterns)
    verdicts = read_verdicts(files, arguments.verdicts)
    watch = watched_rows(files, arguments.watch)
    results = {country: census(country, dump_of(files, arguments, country, env, runner), patterns, verdicts, watch)
               for country in countries}
    if emit_clusters(files, arguments, results):
        return 0
    for result in results.values():
        result.pop('unjudged')
    print(json.dumps({'since': arguments.since, 'countries': results}, ensure_ascii=False, indent=1) if arguments.json
          else render(arguments.since, results))
    return 0


if __name__ == '__main__':
    sys.exit(main(None, machine.environment(), datetime.date.fromtimestamp(machine.wall()), Files.here(), tool_process.SubprocessRunner()))
