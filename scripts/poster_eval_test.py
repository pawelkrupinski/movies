#!/usr/bin/env python3
# script-test-requires: scripts/numpy-requirements.txt numpy
"""Unit tests for poster_eval.py and poster_hash.py over a tiny fixture dataset -- no mirror, no network:

  - the hash reproduces prod's filed hashes bit for bit (three images in scripts/poster_eval_fixtures/; needs vips);
  - the dataset keeps a cluster's real candidates and drops a feed's poster;
  - the vote, the veto and the vote a poster vetoes follow PosterEvidence; a variant's new FP and lost TP are listed;
  - coverage puts each listing in its bucket.

    python3 scripts/poster_eval_test.py
"""
import os
import shutil
import struct
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import poster_eval as pe  # noqa: E402
import poster_hash  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http, HttpFailed, Response  # noqa: E402
from seams.tool_state import KeyValue  # noqa: E402
from tool_process import Captured, Command, RecordingRunner, SubprocessRunner  # noqa: E402


def hash_with_vips(path):
    return poster_hash.hash_file(path, SubprocessRunner(), Files.here(), machine.environment())


class FakeVips:
    """vips as a runner sees it: writes the .v file a `thumbnail` names (what `pixels` bytes it was given), or fails."""

    def __init__(self, files, native, code=0):
        self.files, self.native, self.code, self.commands = files, native, code, []

    def run(self, command):
        return self.capture(command).code

    def capture(self, command):
        self.commands.append(command)
        if self.code == 0:
            self.files.disk.write(command.argv[3], self.native)
        return Captured(self.code, "", "")


def native_vips(width, height, pixels):
    """A one-band 8-bit vips native file: its 64-byte header (little-endian magic) and the pixels."""
    header = b"\xb6\xa6\xf2\x08" + struct.pack("<5i", width, height, 1, 0, 0)
    return header.ljust(64, b"\0") + bytes(pixels)


Fixtures = os.path.join(os.path.dirname(os.path.abspath(__file__)), "poster_eval_fixtures")


def flip(h, bits):
    """`h` with its lowest `bits` bits flipped: a poster `bits` away."""
    return h ^ ((1 << bits) - 1)


X, Y, Z = 0x5555_0000_ffff_0000, 0x0f0f_0f0f_0f0f_0f0f, 0x1234_5678_1234_5678


def listing(venue, raw, url, cands, take, feed=False):
    return {"t": "l", "venue": venue, "raw": raw, "url": url, "feed": feed, "cands": cands, "take": take, "decided": True}


def decision(venue, raw, film):
    return {"t": "d", "fam": f"P\u0000{venue}\u0000{raw}", "keys": [[venue, raw]], "film": film, "basis": "OwnMatch"}


def answer(kind, ref, hashes, unread=False):
    return {"t": "a", "id": f"poster|{kind}|{ref}", "hashes": [str(h) for h in hashes], "paths": [], "unread": unread}


# Cluster A: the right film 1 sits 3 bits from the venue poster, film 2 far. Cluster B: prod took 3, 30 bits off, while
# film 4 sits 2 bits away -- a vote for 4 and a veto of 3. Cluster C: two near-twins both within 4 bits -- no vote.
# Cluster D: one poster votes for 7, another vetoes it (8 within 8, 7 beyond 10 of that one).
Rows = {"pl": [
    listing("Kino A", "Film A", "https://a/a.jpg", [1, 2], 1),
    listing("Kino B", "Film B", "https://b/b.jpg", [3, 4], 3),
    listing("Kino C", "Film C", "https://c/c.jpg", [5, 6], None),
    listing("Kino D", "Film D", "https://d/d1.jpg", [7, 8], None),
    listing("Kino D2", "Film D", "https://d/d2.jpg", [7, 8], None),
    listing("Kino Feed", "Film F", "https://feed/f.jpg", [9], 9, feed=True),
    listing("Kino None", "Film N", None, [9], 9),
    listing("Kino Unread", "Film U", "https://u/u.jpg", [9], 9),
    decision("Kino A", "Film A", 1), decision("Kino B", "Film B", 3), decision("Kino C", "Film C", None),
    {"t": "d", "fam": "D", "keys": [["Kino D", "Film D"], ["Kino D2", "Film D"]], "film": None, "basis": "NoCandidate"},
    decision("Kino Feed", "Film F", 9), decision("Kino None", "Film N", 9), decision("Kino Unread", "Film U", 9),
    answer("venue", "https://a/a.jpg", [X]), answer("venue", "https://b/b.jpg", [Y]), answer("venue", "https://c/c.jpg", [Z]),
    answer("venue", "https://d/d1.jpg", [X]), answer("venue", "https://d/d2.jpg", [Y]), answer("venue", "https://u/u.jpg", [], unread=True),
    answer("film", 1, [flip(X, 3), Z]), answer("film", 2, [flip(X, 20)]), answer("film", 3, [flip(Y, 30)]), answer("film", 4, [flip(Y, 2)]),
    answer("film", 5, [flip(Z, 1)]), answer("film", 6, [flip(Z, 4)]), answer("film", 7, [flip(X, 2), flip(Y, 12)]),
    answer("film", 8, [flip(Y, 6)]), answer("film", 9, [Z]),
]}
JudgementRows = [("pl", "Kino A", "Film A", "tmdb:1", "right"), ("pl", "Kino B", "Film B", "tmdb:4", "right"),
                 ("pl", "Kino B", "Film B", "tmdb:3", "wrong")]


class PosterEvalTest(unittest.TestCase):
    def setUp(self):
        self.cache = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.cache)
        tsv = os.path.join(self.cache, "judgements.tsv")
        with open(tsv, "w") as f:
            f.write("\t".join(pe.Columns) + "\n")
            for row in JudgementRows:
                f.write("\t".join(row + ("open", "", "", "", "2026-11-11", "")) + "\n")
        self.rows = pe.read_judgements(Files.here(), tsv)
        # the unread venue poster is no image either: never fetched
        os.makedirs(os.path.join(self.cache, "img", "v"))
        open(os.path.join(self.cache, "img", pe.Images.venue_name("https://u/u.jpg") + ".fail"), "w").close()
        meta, arrays = pe.build(Rows)
        pe.save(os.path.join(self.cache, "dataset.npz"), meta, arrays, Files.here())
        self.meta, self.arrays = pe.load(os.path.join(self.cache, "dataset.npz"), Files.here())
        self.clusters = {c["keys"][0][1]: i for i, c in enumerate(self.meta["clusters"])}

    def run_variant(self, **variant):
        http, clock = Http.in_memory(lambda request: Response(404)), ManualClock()
        images, tmdb = (pe.Images(self.cache, SubprocessRunner(), Files.here(), machine.environment(), http, clock, KeyValue.in_memory()),
                        pe.TmdbLists(self.cache, Files.here(), http, clock))
        return pe.run_variant(self.meta, self.arrays, images, tmdb, dict(pe.Baseline, **variant))

    def test_the_dataset_keeps_real_candidates_and_drops_a_feeds_poster(self):
        self.assertEqual(sorted(self.clusters), ["Film A", "Film B", "Film C", "Film D", "Film U"])
        self.assertEqual(self.meta["clusters"][self.clusters["Film A"]]["cands"], [1, 2])
        self.assertEqual(self.meta["clusters"][self.clusters["Film D"]]["urls"], ["https://d/d1.jpg", "https://d/d2.jpg"])

    def test_the_vote_and_veto_follow_poster_evidence(self):
        vote, take_vetoed, bits = self.run_variant()
        at = lambda title: self.clusters[title]  # noqa: E731
        self.assertEqual((vote[at("Film A")], bits[at("Film A")]), (1, 3))
        self.assertEqual(vote[at("Film B")], 4)
        self.assertTrue(take_vetoed[at("Film B")])
        self.assertFalse(take_vetoed[at("Film A")])
        self.assertEqual(vote[at("Film C")], -1, "two near-twins within 4 bits: no vote")
        self.assertEqual(vote[at("Film D")], -1, "d1 votes 7, d2 names 8 while 7 stays 12 bits off: vetoed")

    def test_a_stricter_vote_lists_its_lost_true_positive(self):
        labs = pe.labels(self.meta, self.rows)
        results = {"baseline": self.run_variant(), "variant": self.run_variant(vote=2)}
        lines = []
        pe.report(self.meta, labs, results, dict(pe.Baseline, vote=2), out=lines.append)
        text = "\n".join(lines)
        self.assertRegex(text, r"pl\s+baseline\s+5\s+2 \|\s+2\s+0\s+1\.000")
        self.assertRegex(text, r"pl\s+variant\s+5\s+2 \|\s+1\s+0\s+1\.000")
        self.assertIn("LOST TP (judged): 1\n  pl Kino A | Film A: baseline voted 1 at 3 bits, now none", text)
        self.assertIn("NEW FP (judged): 0", text)
        self.assertRegex(text, r"\|\s+0/1\s+1/1 ", "the judged wrong take (B's 3) rightly vetoed, the right one (A's 1) not")

    def test_coverage_buckets(self):
        lines = []
        pe.coverage(self.meta, self.rows, out=lines.append)
        text = "\n".join(lines)
        for bucket, count in [("1 no poster url", 1), ("2 feed poster", 1), ("4 asked, unread", 1), ("7 usable", 5)]:
            self.assertRegex(text, rf"{bucket}.*?\s{count}\s")

    def test_chosen_orders_by_language_then_votes(self):
        posters = [("/de.jpg", "de", 9), ("/en1.jpg", "en", 1), ("/en5.jpg", "en", 5), ("/none.jpg", None, 50), ("/pl.jpg", "pl", 0)]
        self.assertEqual(pe.chosen(posters, "pl", 4), ["/pl.jpg", "/en5.jpg", "/en1.jpg", "/none.jpg"])

    @unittest.skipUnless(shutil.which("vips"), "vips is not installed")
    def test_the_hash_is_prods_bit_for_bit(self):
        with open(os.path.join(Fixtures, "hashes.tsv")) as f:
            filed = [line.split() for line in f if not line.startswith("#")]
        self.assertEqual(len(filed), 3)
        for name, h in filed:
            self.assertEqual(hash_with_vips(os.path.join(Fixtures, name)), int(h), name)


class HashFileOverFakesTest(unittest.TestCase):
    """hash_file's decisions with no vips and no disk: the runner and the files are the fakes."""

    def setUp(self):
        self.files = Files.in_memory()
        self.pixels = [(x * 7 + y * 13) % 256 for y in range(64) for x in range(48)]

    def test_it_hashes_the_slot_vips_wrote_and_runs_vips_single_threaded_for_a_minute_at_most(self):
        vips = FakeVips(self.files, native_vips(48, 64, self.pixels))
        got = poster_hash.hash_file("/p.jpg", vips, self.files, {"PATH": "/bin"})
        self.assertEqual(got, poster_hash.hash_slot(poster_hash.parse_vips(native_vips(48, 64, self.pixels))))
        command = vips.commands[0]
        self.assertEqual((command.argv[:3], command.env, command.timeout),
                         (["vips", "thumbnail", "/p.jpg"], {"PATH": "/bin", "VIPS_CONCURRENCY": "1"}, 60))

    def test_a_poster_vips_cannot_read_has_no_hash(self):
        self.assertIsNone(poster_hash.hash_file("/p.jpg", FakeVips(self.files, b"", code=1), self.files, {}))

    def test_a_slot_file_that_is_not_a_vips_image_has_no_hash(self):
        self.assertIsNone(poster_hash.hash_file("/p.jpg", FakeVips(self.files, (b"\xb6\xa6\xf2\x08" + struct.pack("<5i", 2, 2, 1, 0, 7)).ljust(70, b"\0")), self.files, {}))


class HashCacheTest(unittest.TestCase):
    """Images' hash cache over a state store: each entry written as it is made, read back by the next run, no content hashed twice."""

    def setUp(self):
        self.files, self.state = Files.in_memory(), KeyValue.in_memory()
        self.vips = FakeVips(self.files, native_vips(48, 64, [(x * 7 + y * 13) % 256 for y in range(64) for x in range(48)]))
        self.files.write_bytes("/cache/img/t/a.jpg", b"poster a")

    def images(self):
        return pe.Images("/cache", self.vips, self.files, {}, Http.in_memory(lambda request: Response(404)), ManualClock(), self.state)

    def test_a_hashed_image_is_remembered_by_the_next_run_which_hashes_nothing(self):
        first = self.images()
        first.ensure({"t/a.jpg": "https://t/a.jpg"})
        hashed = first.hash_of("t/a.jpg")
        self.assertIsNotNone(hashed)
        self.assertEqual(1, len(self.vips.commands))
        second = self.images()
        self.assertEqual(hashed, second.hash_of("t/a.jpg"))
        second.ensure({"t/a.jpg": "https://t/a.jpg"})
        self.assertEqual(1, len(self.vips.commands))

    def test_an_image_with_the_same_content_under_another_name_is_not_hashed_again(self):
        images = self.images()
        images.ensure({"t/a.jpg": "https://t/a.jpg"})
        self.files.write_bytes("/cache/img/t/b.jpg", b"poster a")
        images.ensure({"t/b.jpg": "https://t/b.jpg"})
        self.assertEqual(1, len(self.vips.commands))
        self.assertEqual(images.hash_of("t/a.jpg"), images.hash_of("t/b.jpg"))


    def test_two_runs_over_one_store_keep_each_others_entries(self):
        self.files.write_bytes("/cache/img/t/b.jpg", b"poster b")
        first, second = self.images(), self.images()  # both started before either hashed anything
        first.ensure({"t/a.jpg": "https://t/a.jpg"})
        second.ensure({"t/b.jpg": "https://t/b.jpg"})
        later = self.images()
        self.assertEqual((first.hash_of("t/a.jpg"), second.hash_of("t/b.jpg")), (later.hash_of("t/a.jpg"), later.hash_of("t/b.jpg")))
        self.assertNotIn(-1, (later.hash_of("t/a.jpg"), later.hash_of("t/b.jpg")))


class PureHelpersTest(unittest.TestCase):
    def test_a_stored_dataset_is_stale_for_a_country_synced_since_or_an_older_version(self):
        import poster_eval_dataset as ds
        current = {"version": ds.ExtractVersion, "synced": {cc: 100 for cc in ds.Countries}}
        self.assertIsNone(ds.stale_note(current, {cc: 100 for cc in ds.Countries}))
        later = {cc: 100 for cc in ds.Countries}
        later[ds.Countries[0]] = 100 + ds.RefreshHours * 3600 + 1
        self.assertIn(ds.Countries[0], ds.stale_note(current, later))
        self.assertIn("older extract", ds.stale_note(dict(current, version=ds.ExtractVersion - 1), {}))

    def test_a_dataset_is_stored_and_read_back_through_the_disk_and_none_is_there_before(self):
        import poster_eval_dataset as ds
        disk = Files.in_memory()
        self.assertIsNone(ds.stored("/cache/dataset.npz", disk))
        ds.save("/cache/dataset.npz", {"version": 1}, {"a": ds.np.array([1, 2], ds.np.int32)}, disk)
        meta, arrays = ds.stored("/cache/dataset.npz", disk) or ({}, {})
        self.assertEqual(({"version": 1}, [1, 2]), (meta, arrays["a"].tolist()))
        self.assertEqual(["dataset.npz"], disk.list("/cache"))

    def test_the_local_mirror_is_read_through_mongosh_its_sync_times_in_seconds_and_a_country_through_a_scratch_file(self):
        import poster_eval_dataset as ds
        disk = Files.in_memory()

        class Mongosh(RecordingRunner):
            def captured(self, command: Command) -> Captured:
                out = command.env.get("POSTER_EVAL_OUT")
                if out:
                    disk.write_text(out, '[{"t": "l"}]')
                return Captured(0, '{"pl": 90000, "uk": null}', "")

        runner = Mongosh()
        mirror = ds.LocalMirror(runner, {}, disk)
        self.assertEqual(("pl", [{"t": "l"}]), mirror.read_country("pl"))
        self.assertEqual("mongosh", runner.commands[0].argv[0])
        self.assertEqual([], disk.list(os.path.dirname(runner.commands[0].env["POSTER_EVAL_OUT"])))
        self.assertEqual({"pl": 90.0, "uk": 0.0}, ds.LocalMirror(runner, {}, Files.here()).synced())

    def test_a_freshness_answer_warns_on_stale_stays_silent_on_fresh_and_ends_the_run_on_anything_else(self):
        import poster_eval_dataset as ds
        self.assertEqual("", ds.freshness_warning(Captured(0, "", "")))
        self.assertIn("WARNING", ds.freshness_warning(Captured(3, "", "")))
        with self.assertRaises(SystemExit):
            ds.freshness_warning(Captured(2, "", "down"))
        with self.assertRaises(SystemExit):
            ds.synced_seconds(Captured(1, "", "down"))

    def test_missing_lists_are_the_uncached_films_sorted_and_posters_rows_default_votes(self):
        import poster_eval_images as images
        self.assertEqual(["3", "7"], images.missing_lists([7, 3, 5, 3], {"5": []}))
        body = b'{"posters": [{"file_path": "/a.jpg", "iso_639_1": "pl", "vote_count": 4}, {"file_path": "/b.jpg"}]}'
        self.assertEqual([["/a.jpg", "pl", 4], ["/b.jpg", None, 0]], images.poster_rows(body))
        self.assertEqual([], images.poster_rows(None))

    def fetch(self, answers):
        """`http_get` of one URL over scripted answers (a Response, or HttpFailed for no answer), its sleeps on a manual clock."""
        import poster_eval_images as images
        script, clock, pool = list(answers), ManualClock(), images.Pool(4)

        def answer(request):
            reply = script.pop(0)
            if isinstance(reply, Exception):
                raise reply
            return reply
        body = images.http_get(Http.in_memory(answer), clock, "https://x/p.jpg", [pool])
        return body, clock.monotonic(), pool

    def test_an_image_is_the_body_of_the_first_good_answer(self):
        self.assertEqual((b"img", 0.0), self.fetch([Response(200, b"img")])[:2])

    def test_an_overloaded_host_halves_its_pool_and_is_asked_again_after_a_pause(self):
        body, slept, pool = self.fetch([Response(429), Response(200, b"img")])
        self.assertEqual((b"img", 2.0, 2), (body, slept, pool.n))

    def test_a_missing_image_is_not_retried(self):
        self.assertEqual((None, 0.0), self.fetch([Response(404)])[:2])

    def test_no_answer_is_retried_with_a_growing_pause_then_given_up(self):
        down = HttpFailed("down")
        self.assertEqual((None, 6.0), self.fetch([down, down, down])[:2])

    def test_a_missing_tmdb_key_stops_the_run_naming_how_many_lists_wait(self):
        import poster_eval_images as images
        self.assertEqual("k", images.api_key("k", 3))
        with self.assertRaises(SystemExit) as stopped:
            images.api_key(None, 3)
        self.assertIn("3 films' TMDB poster lists", str(stopped.exception))

    def test_the_cache_directory_comes_from_the_env_it_is_given(self):
        args, _ = pe._parse([], {"POSTER_EVAL_CACHE": "/somewhere/posters"})
        self.assertEqual("/somewhere/posters", args.cache)
        args, _ = pe._parse([], {})
        self.assertTrue(args.cache.endswith(".cache/movies-posters"))


if __name__ == "__main__":
    result = unittest.main(exit=False, verbosity=1).result
    sys.exit(0 if result.wasSuccessful() else 1)
