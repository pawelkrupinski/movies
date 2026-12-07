#!/usr/bin/env python3
"""nix/files/log-rates.py: the two log shapes it turns into gauges, on VictoriaLogs answers of the incidents it was written for.

worker-uk's WARN storm of 2026-12-02 (15,763 lines in a day: every failure the workers log is a WARN) and Caddy's 502s to
registry.kinowo.net, which a 14-day read of the logs found all at 04:00Z, the registry stopped for its daily garbage collect.
A rewrite that stops counting either, or drops the always-present registry sample, fails bin/check rather than the next incident.

Run: python3 infra/test/test_log_rates.py   (also run by bin/check)
"""

import importlib.machinery
import importlib.util
import json
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
_PATH = os.path.join(os.path.dirname(HERE), "nix", "files", "log-rates.py")
_LOADER = importlib.machinery.SourceFileLoader("log_rates", _PATH)
_SPEC = importlib.util.spec_from_loader("log_rates", _LOADER)
lr = importlib.util.module_from_spec(_SPEC)
_LOADER.exec_module(lr)

WARN_ANSWER = [json.dumps({"app": "worker-uk", "warns": "431"}), json.dumps({"app": "worker-de", "warns": "0"}),
               json.dumps({"app": "web-pl", "warns": "1"}), json.dumps({"warns": "7"})]  # a line with no app field
CADDY_ANSWER = [json.dumps({"vhost": "registry.kinowo.net", "lines": "6"}), json.dumps({"vhost": "showtimes.cc", "lines": "128"})]


def answering(warn, caddy):
    def fetch(query):
        return warn if "level:WARN" in query else caddy
    return fetch


class Counts(unittest.TestCase):
    def test_reads_each_stats_row_and_drops_a_row_with_no_key(self):
        self.assertEqual({"worker-uk": 431, "worker-de": 0, "web-pl": 1}, lr.counts(WARN_ANSWER + [""], "app", "warns"))


class Render(unittest.TestCase):
    def test_an_app_that_logged_and_did_not_warn_is_a_zero_not_an_absence(self):
        text = lr.publish(answering(WARN_ANSWER, CADDY_ANSWER), 1796000000.0)
        self.assertIn('kinowo_log_warn_lines{app="worker-de"} 0\n', text)
        self.assertIn('kinowo_log_warn_lines{app="worker-uk"} 431\n', text)

    def test_the_registry_sample_is_always_written_and_a_502_count_replaces_it(self):
        quiet = lr.publish(answering(WARN_ANSWER, []), 1796000000.0)
        self.assertIn('kinowo_log_caddy_502_lines{vhost="registry.kinowo.net"} 0\n', quiet)
        busy = lr.publish(answering(WARN_ANSWER, CADDY_ANSWER), 1796000000.0)
        self.assertIn('kinowo_log_caddy_502_lines{vhost="registry.kinowo.net"} 6\n', busy)
        self.assertIn('kinowo_log_caddy_502_lines{vhost="showtimes.cc"} 128\n', busy)

    def test_the_timestamp_and_every_type_header_are_written(self):
        text = lr.publish(answering(WARN_ANSWER, CADDY_ANSWER), 1796000000.7)
        self.assertIn("kinowo_log_rates_last_success_timestamp_seconds 1796000000\n", text)
        for family in ("kinowo_log_warn_lines", "kinowo_log_caddy_502_lines", "kinowo_log_rates_last_success_timestamp_seconds"):
            self.assertIn(f"# TYPE {family} gauge\n", text)

    def test_a_failed_read_raises_so_the_previous_file_stays(self):
        def down(query):
            raise OSError("victoria-logs down")
        with self.assertRaises(OSError):
            lr.publish(down, 1796000000.0)


if __name__ == "__main__":
    unittest.main(verbosity=2)
