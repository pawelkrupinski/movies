#!/usr/bin/env python3
"""Unit tests for unmatched_census.py over a synthetic country dump: no mirror, no mongosh.

    python3 scripts/unmatched_census_test.py
"""
import argparse
import datetime
import io
import json
import os
import re
import sys
import unittest
from contextlib import redirect_stdout

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import unmatched_census  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured  # noqa: E402


def listing(venue, title, film, tmdb=None, basis='NoCandidate', showtimes=1, trace=True):
    return {'listingKey': 'N\0%s\0https://x/%s\0%s' % (venue, film, title), 'filmId': film, 'tmdbId': tmdb,
            'searchTitle': title, 'showtimes': showtimes,
            'trace': {'rawTitle': title, 'year': None, 'basis': basis, 'candidates': ["1 3.0% rank 'X' (2001)"],
                      'refusals': [], 'vetoedBy': None} if trace and not tmdb else None}


DUMP = {'screenings': 9, 'listings': [
    listing('A', 'Matched Film', 'f-matched', tmdb=11),
    listing('A', 'NT Live: Hamlet', 'f-hamlet', basis='BelowThreshold'),
    listing('B', 'NT Live: Hamlet', 'f-hamlet', basis='BelowThreshold'),
    listing('A', 'Close', 'f-close', basis='Vetoed'),
    listing('B', 'Close', 'f-close', basis='Vetoed'),
    listing('C', 'Close', 'f-close', basis='NoCandidate'),
    listing('A', 'Heated Rivalry', 'f-heated'),
    listing('A', 'Untraced Thing', 'f-untraced', trace=False),
    {'listingKey': 'P\0D\0Pooled Title\x002024\0Someone', 'filmId': 'f-pooled', 'tmdbId': None, 'searchTitle': 'x',
     'showtimes': 2, 'trace': None},
]}
PATTERNS = [re.compile(r'\bnt live\b', re.I)]


def verdict(film, title, kind, cause=''):
    return {'country': 'DE', 'filmId': film, 'title': title, 'verdict': kind, 'cause': cause, 'tmdbId': '', 'note': ''}


class CensusTest(unittest.TestCase):
    def test_pooled_listing_key_carries_its_title_in_the_third_part(self):
        self.assertEqual(unmatched_census.listing_title('P\0venue\0The Title\x002024\0dir'), 'The Title')
        self.assertEqual(unmatched_census.listing_title('N\0venue\0https://u\0Other'), 'Other')

    def test_counts_unmatched_listings_and_clusters_by_basis(self):
        result = unmatched_census.census('DE', DUMP, PATTERNS, [], [])
        self.assertEqual((result['listings'], result['clusters'], result['all_listings']), (8, 5, 9))
        self.assertEqual(result['listings_by_basis'], {'BelowThreshold': 2, 'Vetoed': 2, 'NoCandidate': 2, 'NoTrace': 2})
        self.assertEqual(result['clusters_by_basis']['Vetoed'], 1, 'a cluster takes its commonest basis')

    def test_events_are_set_aside_and_counted_under_a_miss_basis(self):
        result = unmatched_census.census('DE', DUMP, PATTERNS, [], [])
        self.assertEqual(result['events'], {'listings': 2, 'clusters': 1, 'under_miss_listings': 2, 'under_miss_clusters': 1})
        self.assertEqual(result['other_clusters'], 4)
        self.assertEqual({cluster['filmId'] for cluster in result['unjudged']}, {'f-close', 'f-heated', 'f-untraced', 'f-pooled'})

    def test_exhaustive_verdicts_count_exact_listings(self):
        verdicts = [verdict('f-close', 'Close', 'real', 'learned-veto'), verdict('f-heated', '', 'not-film'),
                    verdict('f-untraced', '', 'no-candidate'), verdict('f-pooled', '', 'unclear')]
        result = unmatched_census.census('DE', DUMP, PATTERNS, verdicts, [])
        self.assertTrue(result['exhaustive'])
        self.assertEqual(result['buckets']['real/learned-veto']['listings'], 3)
        self.assertEqual(result['buckets']['real/learned-veto']['examples'], ['Close'])

    def test_a_sample_extrapolates_by_its_share_of_clusters(self):
        verdicts = [verdict('f-close', 'Close', 'real', 'learned-veto'), verdict('f-heated', '', 'not-film')]
        result = unmatched_census.census('DE', DUMP, PATTERNS, verdicts, [])
        self.assertFalse(result['exhaustive'])
        self.assertEqual(result['other_listings'], 6)
        self.assertEqual(result['buckets']['real/learned-veto']['listings'], 3, 'half the judged clusters of 6 listings')

    def test_a_verdict_follows_its_title_when_the_film_id_changes(self):
        result = unmatched_census.census('DE', DUMP, PATTERNS, [verdict('f-old-id', 'close', 'real', 'banner')], [])
        self.assertIn('real/banner', result['buckets'])

    def test_a_verdict_of_another_country_does_not_apply(self):
        other = dict(verdict('f-close', 'Close', 'real', 'banner'), country='UK')
        self.assertEqual(unmatched_census.census('DE', DUMP, PATTERNS, [other], [])['buckets'], {})

    def test_watch_list_says_matched_unmatched_or_not_listed(self):
        watch = [('DE', 'matched film'), ('DE', 'Close'), ('DE', 'Gone Film'), ('UK', 'Close')]
        entries = unmatched_census.census('DE', DUMP, PATTERNS, [], watch)['watch']
        self.assertEqual([entry['title'] for entry in entries], ['matched film', 'Close', 'Gone Film'])
        self.assertEqual(entries[0]['now'], [{'listed': 'Matched Film', 'state': 'tmdb 11'}])
        self.assertEqual({hit['state'] for hit in entries[1]['now']}, {'UNMATCHED Vetoed', 'UNMATCHED NoCandidate'})
        self.assertEqual(entries[2]['now'], 'not listed')

    def test_weighted_sample_is_reproducible_and_bounded(self):
        unjudged = unmatched_census.census('DE', DUMP, PATTERNS, [], [])['unjudged']
        first = [cluster['filmId'] for cluster in unmatched_census.weighted_sample(unjudged, 2, seed=7)]
        self.assertEqual(first, [cluster['filmId'] for cluster in unmatched_census.weighted_sample(unjudged, 2, seed=7)])
        self.assertEqual(len(first), 2)


class ScriptedRunner:
    """tool_process.Runner answering every capture with one canned dump; the commands asked are kept."""

    def __init__(self, code=0, stdout=''):
        self.code, self.stdout, self.commands = code, stdout, []

    def run(self, command):
        return self.capture(command).code

    def capture(self, command):
        self.commands.append(command)
        return Captured(self.code, self.stdout, 'boom' if self.code else '')


class CommandLineTest(unittest.TestCase):
    TODAY = datetime.date(2026, 12, 12)

    def setUp(self):
        self.files = Files.in_memory()
        self.directory = '/dumps'
        self.files.write_text('/dumps/DE.json', json.dumps(DUMP))
        self.patterns = '/patterns.txt'
        self.files.write_text(self.patterns, '# comment\n\\bnt live\\b\n')
        self.verdicts = '/verdicts.tsv'

    def write_verdicts(self, text):
        self.files.write_text(self.verdicts, '\t'.join(unmatched_census.VERDICT_COLUMNS) + '\n' + text)

    def main(self, argv, env=None, runner=None):
        return unmatched_census.main(argv, env or {}, self.TODAY, self.files, runner or ScriptedRunner())

    def run_census(self, *extra):
        output = io.StringIO()
        with redirect_stdout(output):
            self.main(['--countries', 'DE', '--from-dump', self.directory, '--event-patterns', self.patterns,
                       '--verdicts', self.verdicts, '--watch', '/none.tsv'] + list(extra))
        return output.getvalue()

    def test_text_and_json_reports_from_a_dump(self):
        self.write_verdicts('DE\tf-close\tClose\treal\tlearned-veto\t901563\t\n')
        self.assertIn('real/learned-veto', self.run_census())
        report = json.loads(self.run_census('--json'))
        self.assertEqual(report['countries']['DE']['judged_clusters'], 1)
        self.assertNotIn('unjudged', report['countries']['DE'])

    def test_unjudged_clusters_are_written_biggest_first(self):
        self.write_verdicts('')
        self.run_census('--emit-unjudged', '/unjudged.tsv')
        rows = self.files.read_text('/unjudged.tsv').splitlines()
        self.assertEqual(rows[0].split('\t')[:3], ['country', 'filmId', 'title'])
        self.assertEqual(rows[1].split('\t')[1], 'f-close')
        self.assertEqual(len(rows), 5)

    def test_a_real_verdict_without_a_known_cause_is_refused(self):
        self.write_verdicts('DE\tf-close\tClose\treal\tbecause\t\t\n')
        with self.assertRaises(SystemExit) as refusal:
            self.run_census()
        self.assertIn('needs a cause', str(refusal.exception))

    def test_prod_port_is_refused(self):
        with self.assertRaises(SystemExit) as refusal:
            self.main(['--mongo', 'mongodb://host:27017', '--from-dump', self.directory])
        self.assertIn('refusing :27017', str(refusal.exception))

    def test_the_default_mirror_is_on_the_port_local_mirror_port_names_and_its_dump_is_kept_under_dump(self):
        self.write_verdicts('')
        runner = ScriptedRunner(stdout=json.dumps(DUMP))
        with redirect_stdout(io.StringIO()):
            self.main(['--countries', 'DE', '--event-patterns', self.patterns, '--verdicts', self.verdicts,
                       '--watch', '/none.tsv', '--dump', '/kept'], {'LOCAL_MIRROR_PORT': '28099'}, runner)
        command = runner.commands[0]
        self.assertEqual(command.argv[1], 'mongodb://127.0.0.1:28099')
        self.assertEqual((command.env['UNMATCHED_CENSUS_SINCE'], json.loads(self.files.read_text('/kept/DE.json'))['screenings']),
                         ('2026-12-12', 9))

    def test_a_failed_mirror_query_stops_the_run(self):
        with self.assertRaises(SystemExit) as refusal:
            unmatched_census.query_mirror('mongodb://m', 'DE', '2026-12-12', {}, ScriptedRunner(code=2))
        self.assertIn('exited 2', str(refusal.exception))

    def test_checked_in_data_files_parse(self):
        disk = Files.here()
        unmatched_census.read_patterns(disk, os.path.join(unmatched_census.DATA, 'event-patterns.txt'))
        self.assertTrue(unmatched_census.read_verdicts(disk, os.path.join(unmatched_census.DATA, 'verdicts.tsv')))


class ClusterFilesTest(unittest.TestCase):
    RESULTS = {'PL': {'unjudged': [{'listings': 1, 'title': 'a'}, {'listings': 5, 'title': 'b'}]}}

    def ask(self, **over):
        return unmatched_census.cluster_files(argparse.Namespace(**{'emit_unjudged': '', 'emit_sample': 0, 'sample_out': '', 'seed': 1, **over}),
                                              self.RESULTS)

    def test_the_unjudged_clusters_go_to_their_file_heaviest_first_and_the_run_goes_on(self):
        files, ends_run = self.ask(emit_unjudged='u.tsv')
        self.assertEqual([('u.tsv', [('PL', self.RESULTS['PL']['unjudged'][1]), ('PL', self.RESULTS['PL']['unjudged'][0])])], files)
        self.assertFalse(ends_run)

    def test_a_sample_without_a_file_goes_to_stdout_and_ends_the_run(self):
        files, ends_run = self.ask(emit_sample=1)
        self.assertEqual(['/dev/stdout'], [path for path, _ in files])
        self.assertTrue(ends_run)
        self.assertEqual((['s.tsv'], False), (lambda r: ([p for p, _ in r[0]], r[1]))(self.ask(emit_sample=1, sample_out='s.tsv')))


class TableTest(unittest.TestCase):
    def test_data_rows_drop_empty_blank_and_comment_rows(self):
        self.assertEqual([['a', 'x'], ['b']], unmatched_census.data_rows([[], [' ', 'x'], ['#c'], ['a', 'x'], ['b']]))

    def test_the_cluster_table_has_its_header_then_a_row_a_cluster_with_the_trace_joined(self):
        cluster = {'filmId': 'f1', 'title': 'T', 'listings': 2, 'basis': 'NoCandidate', 'titles': ['a', 'b', 'c', 'd'],
                   'trace': {'year': 1999, 'candidates': ['x', 'y'], 'refusals': ['r1', 'r2']}}
        bare = dict(cluster, trace=None, titles=['a'])
        table = unmatched_census.cluster_table([('PL', cluster), ('UK', bare)])
        self.assertEqual(['country', 'filmId', 'title', 'listings', 'basis', 'year', 'candidates', 'refusals', 'titles'], table[0])
        self.assertEqual(['PL', 'f1', 'T', 2, 'NoCandidate', 1999, 'x ; y', 'r1 | r2', 'a || b || c'], table[1])
        self.assertEqual(['UK', 'f1', 'T', 2, 'NoCandidate', '', '', '', 'a'], table[2])


if __name__ == '__main__':
    unittest.main()
