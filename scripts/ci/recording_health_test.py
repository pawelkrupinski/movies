#!/usr/bin/env python3
"""Unit tests for recording_health.py, over fabricated enrichment trees shaped as a recording leaves them.

    python3 scripts/ci/recording_health_test.py
"""
import gzip
import json
import os
import pathlib
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import recording_health as health  # noqa: E402

SINCE = 1_760_000_000          # the recording's start, epoch seconds
BEFORE = SINCE - 86_400        # a day earlier: restored from the last recording
DURING = SINCE + 600           # ten minutes in: recorded by this one


class Tree:
    """A country's enrichment tree: recorded responses under <host>/..., remembered failures under
    .enrichment-cache/ as FileEnrichmentCacheStore writes them (gzip of key, kind, fetchedAt, status, method, message)."""

    def __init__(self, root):
        self.root = pathlib.Path(root)
        self.root.mkdir(parents=True, exist_ok=True)
        self.n = 0

    def response(self, host, at, count=1):
        for _ in range(count):
            self.n += 1
            path = self.root / host / "path" / f"r{self.n}"
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("{}")
            os.utime(path, (at, at))
        return self

    def failure(self, url, status, at, count=1, method="GET", message="", request="BYTES"):
        for i in range(count):
            self.n += 1
            body = f"{request} {url}?n={self.n}\nfailed\n{at * 1000}\n{status}\n{method}\n{message or f'HTTP {status}'}"
            path = self.root / ".enrichment-cache" / "ab" / "cd" / f"{self.n:060x}.entry"
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(gzip.compress(body.encode()))
        return self


class RecordingHealthTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.tree = Tree(self.dir.name + "/enrichment-uk")

    def tearDown(self):
        self.dir.cleanup()

    def manifest(self):
        return health.manifest(self.tree.root, SINCE)

    def test_counts_only_what_this_recording_asked(self):
        self.tree.response("api.themoviedb.org", BEFORE, 50).response("api.themoviedb.org", DURING, 7)
        self.tree.failure("https://www.metacritic.com/movie/x", 404, BEFORE, 3)
        self.tree.failure("https://www.metacritic.com/movie/y", 404, DURING, 2)
        origins = self.manifest()["origins"]
        self.assertEqual(origins["api.themoviedb.org"], {"tree": 57, "answered": 7, "notFound": 0, "refused": 0, "refusals": {}, "proxyDown": 0, "originDown": 0})
        self.assertEqual(origins["www.metacritic.com"], {"tree": 0, "answered": 0, "notFound": 2, "refused": 0, "refusals": {}, "proxyDown": 0, "originDown": 0})

    def test_an_entry_whose_compressed_body_is_damaged_is_skipped_as_undecodable(self):
        self.tree.failure("https://www.cineworld.co.uk/api/movies", 403, DURING)
        path = next((self.tree.root / ".enrichment-cache").rglob("*.entry"))
        data = path.read_bytes()
        path.write_bytes(data[:10] + b"\xff\xff\xff" + data[13:])  # a valid gzip header, an invalid deflate block
        self.assertEqual({}, self.manifest()["origins"])

    def test_a_not_found_is_an_answer_and_a_403_a_timeout_or_an_open_circuit_a_refusal(self):
        url = "https://www.cineworld.co.uk/api/movies"
        self.tree.failure(url, 403, DURING, 3).failure(url, 404, DURING, 2).failure(url, 503, DURING)
        self.tree.failure(url, "", DURING, message="java.net.http.HttpTimeoutException: request timed out")
        self.tree.failure(url, "", DURING, message="tools.CircuitOpenException: www.cineworld.co.uk is refusing")
        origin = self.manifest()["origins"]["www.cineworld.co.uk"]
        self.assertEqual(origin["notFound"], 2)
        self.assertEqual(origin["refused"], 6)
        self.assertEqual(origin["refusals"], {"403": 3, "503": 1, "HttpTimeoutException": 1, "CircuitOpenException": 1})

    def test_an_origin_refusing_most_of_what_it_was_asked_is_flagged_without_any_previous_recording(self):
        # Recording 38355584482: every Cineworld detail read refused, nothing of it in the tree.
        self.tree.response("api.themoviedb.org", DURING, 1378)
        self.tree.failure("https://www.cineworld.co.uk/api/gatsby-source-boxofficeapi/movies", 403, DURING, 139)
        flags = health.judge(self.manifest(), None)
        self.assertEqual([(f.origin, f.reason) for f in flags], [("www.cineworld.co.uk", "refusing")])

    def test_a_few_refusals_or_a_minority_of_them_are_not_flagged(self):
        self.tree.failure("https://a.example/x", 403, DURING, health.MIN_REQUESTS - 1)
        self.tree.response("b.example", DURING, 60).failure("https://b.example/x", 503, DURING, 40)
        self.assertEqual(health.judge(self.manifest(), None), [])

    def test_not_found_answers_never_make_an_origin_refusing(self):
        # The rating-site slug probes answer 404 for most of what they ask, by design.
        self.tree.response("www.rottentomatoes.com", DURING, 5).failure("https://www.rottentomatoes.com/m/x", 404, DURING, 90)
        self.assertEqual(health.judge(self.manifest(), None), [])

    def test_an_origin_whose_responses_were_all_in_the_last_recording_and_none_in_this_is_flagged(self):
        previous = {"origins": {"www.cineworld.co.uk": {"tree": 139, "answered": 139, "notFound": 0, "refused": 0, "refusals": {}},
                                "letterboxd.com": {"tree": 3, "answered": 0, "notFound": 0, "refused": 0, "refusals": {}}}}
        self.tree.response("api.themoviedb.org", DURING, 10)
        flags = health.judge(self.manifest(), previous)
        self.assertEqual([(f.origin, f.reason) for f in flags], [("www.cineworld.co.uk", "gone")])

    def test_an_origin_still_holding_responses_it_was_not_asked_again_is_healthy(self):
        previous = {"origins": {"www.cineworld.co.uk": {"tree": 139, "answered": 139, "notFound": 0, "refused": 0, "refusals": {}}}}
        self.tree.response("www.cineworld.co.uk", BEFORE, 139)
        self.assertEqual(health.judge(self.manifest(), previous), [])

    def test_the_table_names_each_flagged_origin_with_its_share_and_what_it_answered_last_time(self):
        self.tree.failure("https://www.cineworld.co.uk/api/movies", 403, DURING, 139)
        previous = {"origins": {"www.cineworld.co.uk": {"tree": 139, "answered": 139, "notFound": 0, "refused": 0, "refusals": {}}}}
        manifest = self.manifest()
        table = health.table(manifest, previous, health.judge(manifest, previous))
        row = next(line for line in table.splitlines() if "www.cineworld.co.uk" in line)
        self.assertIn("**REFUSING**", row)
        self.assertIn("139/139 (100%)", row)
        self.assertIn("403×139", row)
        self.assertIn("0/139 (0%)", row)

    def test_main_writes_the_manifest_and_fails_on_a_flag(self):
        self.tree.failure("https://www.cineworld.co.uk/api/movies", 403, DURING, 139)
        out = pathlib.Path(self.dir.name) / "health.json"
        summary = pathlib.Path(self.dir.name) / "summary.md"
        code = health.main([str(self.tree.root), "--since", "2025-10-09T08:53:20Z", "--write", str(out),
                            "--summary", str(summary), "--title", "united-kingdom"])
        self.assertEqual(code, 1)
        self.assertEqual(json.loads(out.read_text())["origins"]["www.cineworld.co.uk"]["refused"], 139)
        self.assertIn("united-kingdom", summary.read_text())

    def test_main_passes_a_healthy_recording_against_its_previous_manifest(self):
        self.tree.response("api.themoviedb.org", DURING, 30)
        previous = pathlib.Path(self.dir.name) / "previous.json"
        previous.write_text(json.dumps({"origins": {"api.themoviedb.org": {"tree": 20, "answered": 20, "notFound": 0, "refused": 0, "refusals": {}}}}))
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE), "--previous", str(previous)]), 0)

    def test_a_best_effort_origin_refusing_everything_warns_and_never_fails_the_recording(self):
        # Run 469: OMDb's key out of its daily quota answered 401 to all 141 asks. OMDb is the one optional
        # source -- the user's call, 2026-10-20 -- so it is named in the summary but the leg stays healthy.
        self.tree.response("api.themoviedb.org", DURING, 30)
        self.tree.failure("https://www.omdbapi.com/", 401, DURING, 141)
        flags = health.judge(self.manifest(), None)
        self.assertEqual([(f.origin, f.reason, f.blocking) for f in flags], [("www.omdbapi.com", "refusing", False)])
        summary = pathlib.Path(self.dir.name) / "summary.md"
        code = health.main([str(self.tree.root), "--since", str(SINCE), "--summary", str(summary), "--title", "germany"])
        self.assertEqual(code, 0)
        text = summary.read_text()
        self.assertIn("OMDb unavailable: 141 call(s) refused", text)
        self.assertIn("**REFUSING (BEST EFFORT)**", text)

    def test_a_best_effort_origin_gone_from_the_tree_warns_too(self):
        previous = {"origins": {"www.omdbapi.com": {"tree": 191, "answered": 191, "notFound": 0, "refused": 0, "refusals": {}}}}
        self.tree.response("api.themoviedb.org", DURING, 10)
        flags = health.judge(self.manifest(), previous)
        self.assertEqual([(f.origin, f.reason, f.blocking) for f in flags], [("www.omdbapi.com", "gone", False)])

    def test_a_retired_origin_is_never_flagged_gone_nor_refusing(self):
        # The owner, 2026-12-03 (Record scrape fixtures #226/#227): flicks.co.uk is no longer scraped. The last green
        # recording held thousands of its pages; a recording that no longer asks for them is not a vanished origin.
        previous = {"origins": {"www.flicks.co.uk": {"tree": 4000, "answered": 4000, "notFound": 0, "refused": 0, "refusals": {}}}}
        self.tree.response("api.themoviedb.org", DURING, 10)
        self.tree.failure("https://www.flicks.co.uk/movie/x", 403, DURING, 30)
        manifest = self.manifest()
        self.assertEqual(health.judge(manifest, previous), [])
        row = next(line for line in health.table(manifest, previous, []).splitlines() if "www.flicks.co.uk" in line)
        self.assertIn("retired", row)

    def test_an_origin_left_to_expire_is_never_gone_but_still_refusing(self):
        # Record scrape fixtures #263: nothing asks Letterboxd's id redirects any more, so their recorded pages expire.
        previous = {"origins": {"letterboxd.com": {"tree": 102, "answered": 36, "notFound": 0, "refused": 0, "refusals": {}}}}
        self.tree.response("api.themoviedb.org", DURING, 10)
        self.assertEqual(health.judge(self.manifest(), previous), [])
        self.tree.failure("https://letterboxd.com/film/inception/", 403, DURING, health.MIN_REQUESTS)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(self.manifest(), previous)], [("letterboxd.com", "refusing")])

    def test_every_other_origin_still_fails_the_recording_beside_a_best_effort_one(self):
        self.tree.failure("https://www.omdbapi.com/", 401, DURING, 141)
        self.tree.failure("https://api.themoviedb.org/3/movie/1", 429, DURING, 40)
        code = health.main([str(self.tree.root), "--since", str(SINCE)])
        self.assertEqual(code, 1)
        flags = health.judge(self.manifest(), None)
        self.assertEqual([(f.origin, f.blocking) for f in flags], [("api.themoviedb.org", True), ("www.omdbapi.com", False)])

    def test_an_origin_refused_with_the_residential_proxy_unreachable_is_unknown_not_refusing(self):
        # Record scrape fixtures #2238: Cineworld 403s CI's own address, and the recording's direct -> proxy route
        # met Decodo answering `Tunnel failed, got: 503` on every ask. That is the proxy down, not a verdict on the
        # origin: UNKNOWN (exit 3), never a red the code is asked to fix.
        composite = ("java.lang.RuntimeException: All 2 backends failed for get https://www.cineworld.co.uk/api/movies:\n"
                     "  direct: HttpStatusException: HTTP 403 for GET https://www.cineworld.co.uk/api/movies\n"
                     "  proxy: IOException: Tunnel failed, got: 503")
        self.tree.response("api.themoviedb.org", DURING, 30)
        self.tree.failure("https://www.cineworld.co.uk/api/movies", "", DURING, 66, message=composite)
        flags = health.judge(self.manifest(), None)
        self.assertEqual([(f.origin, f.reason) for f in flags], [("www.cineworld.co.uk", "proxy-unreachable")])
        summary = pathlib.Path(self.dir.name) / "summary.md"
        code = health.main([str(self.tree.root), "--since", str(SINCE), "--summary", str(summary), "--title", "uk"])
        self.assertEqual(code, 3)
        self.assertIn("UNKNOWN: the residential proxy was unreachable", summary.read_text())
        self.assertIn("**PROXY-UNREACHABLE (UNKNOWN)**", summary.read_text())

    def test_a_proxy_that_hung_up_or_let_its_connect_time_out_was_unreachable_too(self):
        # Record scrape fixtures #2265, the same Decodo outage: 103 of Cineworld's 156 asks met `Tunnel failed, got: 503`
        # and the other 53 a proxy port that took the connection and hung up before any answer -- java.net.http's
        # `HTTP/1.1 header parser received no bytes` -- booked as Cineworld's own refusals. Had they outnumbered the
        # 503s, the outage would have read as Cineworld refusing: a code red. A CONNECT the proxy let time out never
        # reached the origin either; a request that timed out through an open tunnel did, and stays a refusal.
        url = "https://www.cineworld.co.uk/api/gatsby-source-boxofficeapi/movies"

        def composite(proxy):
            return (f"java.lang.RuntimeException: All 2 backends failed for getBytes {url}:\n"
                    f"  direct: HttpStatusException: HTTP 403 for GET {url}\n"
                    f"  proxy: {proxy}")
        self.tree.failure(url, "", DURING, 30, message=composite("IOException: HTTP/1.1 header parser received no bytes"))
        self.tree.failure(url, "", DURING, 10, message=composite("HttpTimeoutException: proxy tunneling CONNECT request timed out"))
        self.tree.failure(url, "", DURING, 5, message=composite("IOException: Tunnel failed, got: 503"))
        self.tree.failure(url, "", DURING, 4, message=composite("HttpTimeoutException: request timed out"))
        manifest = self.manifest()
        self.assertEqual((manifest["origins"]["www.cineworld.co.uk"]["refused"], manifest["origins"]["www.cineworld.co.uk"]["proxyDown"]), (49, 45))
        self.assertEqual([(f.origin, f.reason) for f in health.judge(manifest, None)], [("www.cineworld.co.uk", "proxy-unreachable")])
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), 3)

    def test_an_origin_that_refused_through_a_working_proxy_too_is_still_refusing(self):
        composite = ("java.lang.RuntimeException: All 2 backends failed for get https://www.cineworld.co.uk/api/movies:\n"
                     "  direct: HttpStatusException: HTTP 403 for GET https://www.cineworld.co.uk/api/movies\n"
                     "  proxy: HttpStatusException: HTTP 403 for GET https://www.cineworld.co.uk/api/movies")
        self.tree.failure("https://www.cineworld.co.uk/api/movies", "", DURING, 66, message=composite)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(self.manifest(), None)], [("www.cineworld.co.uk", "refusing")])
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), 1)

    def test_an_origin_answering_5xx_on_every_route_is_down_for_everyone_unknown_and_no_red(self):
        # Record scrape fixtures #186 (the owner, 2026-11-14): www.kinomuza.pl answered 503 to all 22 of the recording's
        # asks, direct AND through production's proxy, and to every request for hours after -- the site's own outage.
        url = "https://www.kinomuza.pl/movie/buty-nieboszczyka/"
        both = ("tools.AllBackendsFailedException: All 2 backends failed for getBytes " + url + ":\n"
                "  direct: HttpStatusException: HTTP 503 for GET " + url + "\n  proxy: HttpStatusException: HTTP 503 for GET " + url)
        self.tree.response("www.kinomuza.pl", BEFORE, 72)
        self.tree.failure(url, "", DURING, 22, message=both)
        manifest = self.manifest()
        self.assertEqual(manifest["origins"]["www.kinomuza.pl"]["originDown"], 22)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(manifest, None)], [("www.kinomuza.pl", "origin-down")])
        summary, written = pathlib.Path(self.dir.name) / "summary.md", pathlib.Path(self.dir.name) / "manifest.json"
        code = health.main([str(self.tree.root), "--since", str(SINCE), "--summary", str(summary), "--write", str(written), "--title", "pl"])
        self.assertEqual(code, health.UNKNOWN_EXIT)
        self.assertIn("UNKNOWN: down for everyone", summary.read_text())
        self.assertEqual(json.loads(written.read_text())["flags"], {"www.kinomuza.pl": "origin-down"})

    def test_an_origin_timing_out_on_every_route_is_down_for_everyone_too(self):
        # Record scrape fixtures #207: www.iluzjon.fn.org.pl let 25 of the recording's 28 asks time out, direct AND
        # through production's proxy, and answered in a quarter of a second an hour later -- the site's outage, not a block.
        url = "https://www.iluzjon.fn.org.pl/filmy/info/7947/nikt-nie-wie.html"
        both = ("tools.AllBackendsFailedException: All 2 backends failed for getBytes " + url + ":\n"
                "  direct: HttpTimeoutException: request timed out\n  proxy: HttpTimeoutException: request timed out")
        self.tree.response("www.iluzjon.fn.org.pl", BEFORE, 70)
        self.tree.failure(url, "", DURING, 25, message=both)
        manifest = self.manifest()
        self.assertEqual(manifest["origins"]["www.iluzjon.fn.org.pl"]["originDown"], 25)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(manifest, None)],
                         [("www.iluzjon.fn.org.pl", "origin-down")])
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), health.UNKNOWN_EXIT)

    def test_an_origin_whose_certificate_fails_on_every_route_is_down_for_everyone_too(self):
        # Record scrape fixtures #294: kinopodbaranami.pl's certificate expired 2026-12-27T22:33Z, so all 23 of the
        # recording's asks failed the TLS handshake direct AND through production's proxy -- the site's outage, not a block.
        url = "https://kinopodbaranami.pl/film.php?film_id=13146"
        pkix = ("SSLHandshakeException: (certificate_unknown) PKIX path building failed: "
                "sun.security.provider.certpath.SunCertPathBuilderException: unable to find valid certification path to requested target")
        both = ("tools.AllBackendsFailedException: All 2 backends failed for getBytes " + url + ":\n"
                "  direct: " + pkix + "\n  proxy: " + pkix)
        self.tree.response("kinopodbaranami.pl", BEFORE, 60)
        self.tree.failure(url, "", DURING, 23, message=both)
        manifest = self.manifest()
        self.assertEqual(manifest["origins"]["kinopodbaranami.pl"]["originDown"], 23)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(manifest, None)], [("kinopodbaranami.pl", "origin-down")])
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), health.UNKNOWN_EXIT)

    def test_a_certificate_failure_on_our_direct_path_with_a_block_through_the_proxy_stays_refusing(self):
        url = "https://kinopodbaranami.pl/film.php?film_id=1"
        blocked = ("tools.AllBackendsFailedException: All 2 backends failed:\n  direct: SSLHandshakeException: "
                   "(certificate_unknown) PKIX path building failed\n  proxy: HttpStatusException: HTTP 403 for GET " + url)
        self.tree.failure(url, "", DURING, 25, message=blocked)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(self.manifest(), None)], [("kinopodbaranami.pl", "refusing")])

    def test_a_timeout_on_our_direct_path_with_a_block_through_the_proxy_stays_refusing(self):
        url = "https://www.iluzjon.fn.org.pl/filmy/info/1/x.html"
        blocked = ("tools.AllBackendsFailedException: All 2 backends failed:\n  direct: HttpTimeoutException: request timed out"
                   "\n  proxy: HttpStatusException: HTTP 403 for GET " + url)
        self.tree.failure(url, "", DURING, 25, message=blocked)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(self.manifest(), None)],
                         [("www.iluzjon.fn.org.pl", "refusing")])

    def test_a_block_on_us_stays_refusing_a_403_or_a_5xx_on_our_direct_path_alone(self):
        url = "https://www.kinomuza.pl/movie/x/"
        blocked = ("tools.AllBackendsFailedException: All 2 backends failed:\n  direct: HttpStatusException: HTTP 403 for GET " + url +
                   "\n  proxy: HttpStatusException: HTTP 403 for GET " + url)
        direct_only = ("tools.AllBackendsFailedException: All 2 backends failed:\n  direct: HttpStatusException: HTTP 503 for GET " + url +
                       "\n  proxy: HttpStatusException: HTTP 429 for GET " + url)
        self.tree.failure(url, "", DURING, 15, message=blocked).failure(url, "", DURING, 15, message=direct_only)
        self.assertEqual([(f.origin, f.reason) for f in health.judge(self.manifest(), None)], [("www.kinomuza.pl", "refusing")])
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), 1)

    def test_a_real_refusal_beside_a_proxy_outage_is_still_a_red(self):
        down = "java.lang.RuntimeException: All 2 backends failed:\n  direct: HTTP 403\n  proxy: HttpConnectTimeoutException: HTTP connect timed out"
        self.tree.failure("https://www.cineworld.co.uk/api/movies", "", DURING, 30, message=down)
        self.tree.failure("https://api.themoviedb.org/3/movie/1", 429, DURING, 40)
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE)]), 1)

    def test_a_missing_previous_manifest_falls_back_to_the_absolute_floor(self):
        self.tree.response("api.themoviedb.org", DURING, 30)
        missing = pathlib.Path(self.dir.name) / "none.json"
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE), "--previous", str(missing)]), 0)


    def test_a_tree_it_cannot_read_is_no_verdict_never_a_healthy_one_nor_a_flag(self):
        # exit 2, which the publish step fails the leg on as unjudged: never 0 (an empty manifest published as the
        # next recording's baseline) nor 1 (an origin named as refusing that refused nothing)
        missing = pathlib.Path(self.dir.name) / "no-such-tree"
        self.assertEqual(health.main([str(missing), "--since", str(SINCE)]), 2)
        empty = pathlib.Path(self.dir.name) / "empty-tree"
        empty.mkdir()
        self.assertEqual(health.main([str(empty), "--since", str(SINCE)]), 2)
        self.tree.response("api.themoviedb.org", DURING, 30)
        torn = pathlib.Path(self.dir.name) / "torn.json"
        torn.write_text('{"origins": ')
        self.assertEqual(health.main([str(self.tree.root), "--since", str(SINCE), "--previous", str(torn)]), 2)

class PureCountsTest(unittest.TestCase):
    def test_an_origin_is_a_directory_not_named_with_a_dot(self):
        self.assertEqual(health.host_names({"a.com": True, ".git": True, "notes.txt": False}), ["a.com"])

    def test_every_file_is_held_and_those_written_since_answered(self):
        origins = {}
        health.add_responses(origins, {"a.com": [[5.0, 15.0], [20.0]], "b.com": []}, 10.0)
        self.assertEqual((origins["a.com"]["tree"], origins["a.com"]["answered"]), (3, 2))
        self.assertEqual(origins["b.com"], health.origin_counts())

    def test_a_failure_counts_against_its_origin(self):
        origins = {}
        health.add_failures(origins, [("GET https://a.com/x", "404", ""), ("https://a.com/y", "403", "Forbidden")])
        self.assertEqual((origins["a.com"]["notFound"], origins["a.com"]["refused"], origins["a.com"]["refusals"]), (1, 1, {"403": 1}))

    def test_only_the_outputs_asked_are_written(self):
        this = {"since": 1.0, "origins": {}}
        self.assertEqual(health.outputs(None, None, this, [], "r"), [])
        self.assertEqual(health.outputs("m.json", "s.md", this, [health.Flag("a.com", "gone")], "r"),
                         [("m.json", "w", json.dumps({**this, "flags": {"a.com": "gone"}}, indent=1, sort_keys=True)),
                          ("s.md", "a", "r\n")])


class BeneathTest(unittest.TestCase):
    def test_names_are_joined_under_the_tree(self) -> None:
        self.assertEqual(["/t/a", "/t/b"], health.beneath("/t", ["a", "b"]))


class PresentTest(unittest.TestCase):
    def test_unread_failures_are_dropped_and_the_rest_kept_in_order(self) -> None:
        self.assertEqual([("a", "1", "m"), ("b", "2", "n")], health.present([("a", "1", "m"), None, ("b", "2", "n")]))


if __name__ == "__main__":
    unittest.main()
