#!/usr/bin/env python3
"""Unit tests for identity_rule_ablation.py: which rules are ablated, how they are batched, and how a round's outcomes
settle rules, split movers and name interactions.

    python3 scripts/identity_rule_ablation_test.py
"""
import argparse
import json
import os
import sys
import unittest
from types import SimpleNamespace
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_rule_ablation as ablation  # noqa: E402
import identity_rule_ablation_values as v  # noqa: E402
from seams.tool_files import Files  # noqa: E402


def run(files, *argv):
    return ablation.main(list(argv), files)


def outcome(moved=0, **buckets):
    o = ablation.empty_outcome()
    o["moved"] = moved
    o.update(buckets)
    return o


class RulesTest(unittest.TestCase):
    def test_a_veto_naming_a_film_or_feed_is_ablated_as_its_family(self):
        self.assertEqual(ablation.family("veto:vetoed-not-released-in-gb-as-namesake-1382513-is"),
                         "veto:vetoed-not-released-in-gb-as-namesake-*")
        self.assertEqual(ablation.family("veto:named-only-by-the-title-its-feed-p-https-www-kinoheld-de-film-x-copied"),
                         "veto:named-only-by-the-title-its-feed-*")
        self.assertEqual(ablation.family("veto:seasonsapart"), "veto:seasonsapart")

    def test_identity_rules_leave_out_learned_rules_and_reasons_and_read_a_pooled_rule_as_its_acceptance(self):
        rules = ablation.identity_rules({"accept:sole-work": 3, "pooled:unrivalled-calibrated": 2, "veto:learned-runtime-gap-36": 9,
                                         "apart:learned-x": 1, "refused:sole-work:none": 5, "format:2D": 4, "title:x": 1,
                                         "veto:vetoed-not-released-in-gb-as-namesake-1-is": 1,
                                         "veto:vetoed-not-released-in-gb-as-namesake-2-is": 2})
        self.assertEqual(rules, {"accept:sole-work": 3, "accept:unrivalled-calibrated": 2,
                                 "veto:vetoed-not-released-in-gb-as-namesake-*": 3})


class BatchesTest(unittest.TestCase):
    def test_rules_are_batched_by_kind_countries_and_whether_they_fire(self):
        countries = {"title:a": {"pl"}, "title:b": {"pl"}, "title:c": {"pl"}, "title:d": None, "veto:x": None}
        out = ablation.batches(countries, countries.get, {"title:a": 1, "title:b": 4}, hot_size=1, cold_size=10)
        self.assertEqual([(c["rules"], c["countries"]) for c in out],
                         [(["title:d"], None), (["title:c"], ["pl"]), (["title:a"], ["pl"]), (["title:b"], ["pl"]), (["veto:x"], None)])
        self.assertEqual(len({c["id"] for c in out}), len(out))


class FirstBatchesTest(unittest.TestCase):
    def options(self, **over):
        o = {"kinds": "title,veto", "only": "", "hot": 1, "cold": 10, "shard": ""}
        return argparse.Namespace(**{**o, **over})

    def test_the_baseline_s_title_and_identity_rules_are_counted_and_batched_by_what_they_fire(self):
        titles = {"title:a": {"pl"}, "title:b": None}
        fired, pending = ablation.first_batches(self.options(), {"veto:x": 3, "learned-veto:y": 9}, titles)
        self.assertEqual({"title:a": 0, "title:b": 0, "veto:x": 3}, fired)
        self.assertEqual({"title:a", "title:b", "veto:x"}, {r for c in pending for r in c["rules"]})

    def test_kinds_and_only_narrow_the_rules(self):
        titles = {"title:a": {"pl"}}
        fired, _ = ablation.first_batches(self.options(kinds="veto"), {"veto:x": 3}, titles)
        self.assertEqual({"veto:x": 3}, fired)
        fired, _ = ablation.first_batches(self.options(only="title:a,veto:x"), {"veto:x": 3}, titles)
        self.assertEqual({"title:a": 0, "veto:x": 3}, fired)


class NextRoundTest(unittest.TestCase):
    def test_a_batch_moving_nothing_settles_every_rule_and_a_mover_splits_until_one_rule(self):
        configs = [{"id": "b001", "rules": ["r1", "r2"], "countries": None},
                   {"id": "b002", "rules": ["r3", "r4", "r5"], "countries": ["pl"]},
                   {"id": "b003", "rules": ["r6"], "countries": None}]
        results = {"b001": outcome(), "b002": outcome(2), "b003": outcome(1, cure=1)}
        nxt, settled, interactions = ablation.next_round(results, configs)
        self.assertEqual(sorted(settled), ["r1", "r2", "r6"])
        self.assertEqual(settled["r6"]["cure"], 1)
        self.assertEqual([(c["id"], c["rules"], c["countries"]) for c in nxt],
                         [("b002a", ["r3"], ["pl"]), ("b002b", ["r4", "r5"], ["pl"])])
        self.assertEqual(interactions, [])

    def test_two_halves_moving_nothing_under_a_moving_parent_are_an_interaction(self):
        parent = outcome(3)
        configs = [{"id": "b002a", "rules": ["r3"], "countries": None, "parentMoved": parent},
                   {"id": "b002b", "rules": ["r4"], "countries": None, "parentMoved": parent}]
        _, settled, interactions = ablation.next_round({"b002a": outcome(), "b002b": outcome()}, configs)
        self.assertEqual(interactions, [(["r3", "r4"], parent)])
        self.assertEqual(sorted(settled), ["r3", "r4"])


class GateTest(unittest.TestCase):
    def test_an_executable_runs_the_command_and_any_other_path_is_a_lockf_file(self):
        import tempfile
        with tempfile.TemporaryDirectory() as d:
            runner, lock = os.path.join(d, "heavy-run"), os.path.join(d, "heavy.lock")
            open(runner, "w").close()
            os.chmod(runner, 0o755)
            files = Files.here()  # the executable bit is the disk's own
            self.assertEqual(ablation.gate(files, runner), [runner])
            self.assertEqual(ablation.gate(files, lock), ["lockf", "-t", "7200", lock])
            self.assertEqual(ablation.gate(files, ""), [])


class RelayTest(unittest.TestCase):
    def test_the_sbt_run_s_progress_reaches_the_job_log_as_it_comes_and_the_whole_output_the_sbt_log(self):
        # run 3559: the row timed out with its progress only in sbt-573.log, whose upload the timeout cancelled
        import contextlib
        import io
        import tempfile
        script = ("echo '[info] compiling 3 Scala sources'; echo '[info] [ablation pl] base: 10 listings in 1.0s'; "
                  "echo '[ablation pl] b001: 2 moved in 3.5s'; echo '[de] FAILED: boom' >&2; exit 3")
        with tempfile.TemporaryDirectory() as d:
            log, shown = os.path.join(d, "sbt.log"), io.StringIO()
            with contextlib.redirect_stdout(shown):
                status = ablation.relay(Files.here(), ["sh", "-c", script], d, log, now=lambda: "16:23:20Z")
            self.assertEqual(status, 3)
            self.assertEqual(shown.getvalue().splitlines(), ["16:23:20Z [ablation pl] base: 10 listings in 1.0s",
                                                             "16:23:20Z [ablation pl] b001: 2 moved in 3.5s",
                                                             "16:23:20Z [de] FAILED: boom"])
            self.assertEqual(len(open(log, encoding="utf-8").read().splitlines()), 4)

    def test_the_run_does_not_inherit_this_process_s_stdin(self):
        # an inherited terminal stdin stops a background group that touches it (sbt's launcher runs stty)
        import contextlib
        import io
        import tempfile
        reader, writer = os.pipe()
        os.write(writer, b"[ablation pl] leaked\n")
        os.close(writer)
        saved = os.dup(0)
        os.dup2(reader, 0)
        files = Files.in_memory()
        try:
            with tempfile.TemporaryDirectory() as d, contextlib.redirect_stdout(io.StringIO()):
                ablation.relay(files, ["cat"], d, "/out/sbt.log")
        finally:
            os.dup2(saved, 0)
            os.close(saved)
            os.close(reader)
        self.assertFalse(files.exists("/out/sbt.log"))  # cat read nothing, so nothing was logged

    def test_the_log_is_written_through_the_files_seam_and_the_clock_stamps_the_progress_in_utc(self):
        import contextlib
        import io
        from unittest import mock
        files, shown = Files.in_memory(), io.StringIO()
        with contextlib.redirect_stdout(shown), mock.patch.object(ablation.machine, "wall", return_value=3600.0):
            ablation.relay(files, ["sh", "-c", "echo '[ablation pl] b001: 2 moved in 3.5s'; echo plain"], "/", "/out/sbt.log")
        self.assertEqual(files.read_text("/out/sbt.log"), "[ablation pl] b001: 2 moved in 3.5s\nplain\n")
        self.assertEqual(shown.getvalue(), "01:00:00Z [ablation pl] b001: 2 moved in 3.5s\n")

    def test_past_the_deadline_the_sbt_run_s_whole_process_group_is_ended_and_the_run_stops(self):
        # run 3583: the default two recordings need ~60 minutes, its row's bounded step 34
        import contextlib
        import io
        import tempfile
        with tempfile.TemporaryDirectory() as d:
            log, child = os.path.join(d, "sbt.log"), os.path.join(d, "child.pid")
            # the member outlives the leader by a second, as sbt's forked JVMs outlive sbt's launcher (Main #2583)
            member = f"trap 'sleep 1; exit 0' TERM; echo \\$\\$ > {child}; while :; do sleep 0.1; done"
            script = (f"sh -c \"{member}\" & while [ ! -s {child} ]; do sleep 0.05; done; "
                      "echo '[ablation pl] b001: 0 moved in 8.0s'; wait")
            with contextlib.redirect_stdout(io.StringIO()), self.assertRaises(ablation.Deadline):
                ablation.relay(Files.here(), ["sh", "-c", script], d, log, past_deadline=lambda: True)
            # the member, which would loop forever, is gone: the whole group was ended and waited for, not only its leader
            pid = int(open(child).read())
            with self.assertRaises(ProcessLookupError):
                os.kill(pid, 0)

    def test_a_group_of_only_zombies_answering_eperm_counts_as_gone(self):
        # macOS answers EPERM, not ESRCH, to a kill of a group whose members are all zombies: a flake under load
        from unittest import mock
        p = mock.Mock(pid=4242)
        with mock.patch.object(ablation.os, "killpg", side_effect=PermissionError(1, "Operation not permitted")):
            ablation.end_group(p)
            self.assertTrue(ablation.group_gone(p, 1))

    def test_a_run_cut_at_its_deadline_keeps_its_round_and_ends_well(self):
        import contextlib
        import io
        import json
        from unittest import mock
        files, d = Files.in_memory(), "/out"
        pending = [{"id": "b001", "rules": ["title:x"], "countries": None}]
        files.write_text(os.path.join(d, "state.json"),
                         json.dumps({"round": 1, "settled": {}, "interactions": [], "pending": pending, "fired": {}}))
        with mock.patch.object(ablation, "run_recordings", side_effect=ablation.Deadline()), \
                mock.patch.object(ablation, "read_judgements", return_value=[]), \
                contextlib.redirect_stdout(io.StringIO()) as shown:
            status = run(files, "--out", d, "--recordings", "573", "--deadline-minutes", "28")
        self.assertEqual(status, 0)
        self.assertEqual(json.loads(files.read_text(os.path.join(d, "state.json")))["pending"], pending)
        self.assertIn("stopped at the 28-minute deadline in round 1", shown.getvalue())
        self.assertTrue(files.exists(os.path.join(d, "report.md")))


class ShardAndMergeTest(unittest.TestCase):
    def test_shards_split_the_first_round_and_merge_back_whole(self):
        configs = [{"id": f"b{i}", "rules": [f"r{i}"]} for i in range(5)]
        shards = [ablation.shard_of(configs, f"{i}/2") for i in range(2)]
        self.assertEqual([[c["id"] for c in s] for s in shards], [["b0", "b2", "b4"], ["b1", "b3"]])
        self.assertEqual(ablation.shard_of(configs, ""), configs)
        merged = ablation.merge([{"round": 3, "settled": {"r0": outcome()}, "interactions": [], "fired": {"r0": 2}, "pending": []},
                                 {"round": 2, "settled": {"r1": outcome(1)}, "interactions": [{"rules": ["a"]}], "fired": {}, "pending": []}])
        self.assertEqual(sorted(merged["settled"]), ["r0", "r1"])
        self.assertEqual((merged["round"], merged["interactions"], merged["fired"]), (3, [{"rules": ["a"]}], {"r0": 2}))

    def test_configurations_left_for_the_next_dispatch_are_no_failure_of_the_merge(self):
        # run 3583's collect: one round per dispatch always leaves the movers' halves pending
        import contextlib
        import io
        import json
        files = Files.in_memory()
        files.write_text("/shards/state.json",
                         json.dumps({"round": 2, "settled": {"r0": outcome()}, "interactions": [], "fired": {},
                                     "pending": [{"id": "b001a", "rules": ["r1"]}]}))
        with contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual(run(files, "--out", "/merged", "--merge", "/shards"), 0)
        self.assertTrue(files.exists("/merged/report.md"))

    def test_the_merge_finds_each_shard_s_state_however_the_download_laid_the_shards_out(self):
        # run 42377038878's collect: download-artifact@v6 extracts a pattern matching ONE artifact straight into its
        # path (shards/ablation/state.json), two or more each into a directory of its name (shards/<name>/ablation/...)
        import contextlib
        import io
        import json

        def state(rule):
            return {"round": 1, "settled": {rule: outcome()}, "interactions": [], "fired": {}, "pending": []}

        layouts = {"one artifact": {"ablation/state.json": state("r0")},
                   "two artifacts": {"identity-rule-ablation-shard-0/ablation/state.json": state("r0"),
                                     "identity-rule-ablation-shard-1/ablation/state.json": state("r1")}}
        for layout, laid in layouts.items():
            with self.subTest(layout):
                files = Files.in_memory()
                for path, content in laid.items():
                    files.write_text(os.path.join("/shards", path), json.dumps(content))
                with contextlib.redirect_stdout(io.StringIO()):
                    self.assertEqual(run(files, "--out", "/merged", "--merge", "/shards"), 0)
                self.assertEqual(sorted(json.loads(files.read_text("/merged/state.json"))["settled"]),
                                 sorted(r for s in laid.values() for r in s["settled"]))

    def test_a_merge_that_finds_no_shard_state_fails_saying_where_it_looked(self):
        import contextlib
        import io
        err = io.StringIO()
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(err):
            self.assertEqual(run(Files.in_memory(), "--out", "/merged", "--merge", "/empty"), 1)
        self.assertIn("no shard state.json under", err.getvalue())

    def test_sbt_runs_against_ci_s_mongodb_when_one_is_named(self):
        old = os.environ.pop("MONGODB_URI", None)
        try:
            self.assertTrue(ablation.sbt_argv("/r", "x")[-2].endswith("scripts/it-local.sh"))
            os.environ["MONGODB_URI"] = "mongodb://127.0.0.1:27017"
            self.assertEqual(ablation.sbt_argv("/r", "x"), ["nice", "-n", "10", "sbt", "x"])
        finally:
            os.environ.pop("MONGODB_URI", None)
            if old is not None:
                os.environ["MONGODB_URI"] = old


class HarmOnlyTest(unittest.TestCase):
    def test_a_rule_does_only_harm_when_removing_it_cures_and_costs_no_right_take(self):
        self.assertTrue(v.harm_only(outcome(2, cure=1, unjudged=1)))
        self.assertFalse(v.harm_only(outcome(2, cure=1, **{"right-lost": 1})))
        self.assertFalse(v.harm_only(outcome(1, **{"gained-right": 1})))


class ValuesTest(unittest.TestCase):
    def test_title_rules_and_fired_counts_parse_from_their_lines(self):
        self.assertEqual({"title:a": None, "title:b": {"pl", "uk"}}, v.parse_title_rules(["a\tx\t*\n", "\n", "b\tx\tpl,uk\n"]))
        self.assertEqual({"accept:r": 3, "veto:v": 0}, v.parse_fired(["accept:r\t3\n", "\n", "veto:v\t0\n"]))

    def test_moves_split_into_the_baseline_and_head_takes(self):
        move = {"key": "k", "venue": "v", "rawTitle": "T", "base": {"film": "f1", "filmTitle": "F1", "basis": "b1"},
                "head": {"film": "f2", "filmTitle": "F2", "basis": "b2"}}
        base, head = v.parse_moves([json.dumps(move) + "\n", "\n"])
        self.assertEqual(("f1", "f2"), (base[0]["film"], head[0]["film"]))

    def test_countries_are_the_enrichment_directories_sorted(self):
        self.assertEqual(["de", "pl"], v.countries_in(["corpus", "enrichment-pl", "enrichment-de"]))

    def test_only_progress_lines_show(self):
        self.assertEqual("[ablation pl] b001 done", v.progress_text("[info] [ablation pl] b001 done\n"))
        self.assertEqual("[pl] FAILED: x", v.progress_text("[pl] FAILED: x"))
        self.assertEqual("", v.progress_text("compiling"))

    def test_the_gate_is_a_runner_a_lockf_file_or_nothing(self):
        self.assertEqual(["/run"], v.gate_argv("/run", True))
        self.assertEqual(["lockf", "-t", "7200", "/l"], v.gate_argv("/l", False))
        self.assertEqual([], v.gate_argv("", False))

    def test_a_process_group_is_gone_gave_up_on_or_waited_for(self):
        self.assertIs(v.GroupWait.GONE, v.group_wait(False, 9, 1))
        self.assertIs(v.GroupWait.GAVE_UP, v.group_wait(True, 2, 1))
        self.assertIs(v.GroupWait.KEEP_WAITING, v.group_wait(True, 1, 1))

    def test_the_moves_files_expected_are_each_configurations_over_the_countries_it_reaches(self):
        configs = [{"id": "b1", "countries": ["pl"]}, {"id": "b2", "countries": None}]
        paths = v.moves_paths(configs, "r", {"rec": ["pl", "uk"]})
        self.assertEqual([("b1", "rec/pl", "pl", "r/rec/b1/moves-pl.jsonl"), ("b2", "rec/pl", "pl", "r/rec/b2/moves-pl.jsonl"),
                          ("b2", "rec/uk", "uk", "r/rec/b2/moves-uk.jsonl")], paths)
        self.assertEqual(["rec/uk"], v.noisy_labels("r", {"rec": ["pl", "uk"]}, lambda path: path.endswith("moves-uk.jsonl")))

    def test_the_report_lists_the_movers_and_those_that_moved_nothing(self):
        settled = {"r1": outcome(2, cure=1, examples=["e"]), "r0": outcome(0)}
        text = v.report_text({"settled": settled, "fired": {"r1": 4}, "interactions": []})
        self.assertIn("rules settled: 2; move takes: 1; move none: 1; only harm: 1", text)
        self.assertIn("| `r1` | 4 | 2 | 1 |", text)
        self.assertIn("- `r0` (fired 0)", text)


class RoundsTest(unittest.TestCase):
    def test_rounds_run_while_configurations_are_pending_and_under_max_rounds(self):
        def rounds_run(pending, max_rounds, settles_after=None):
            state, ran, saved = {"pending": list(pending)}, [], []

            def one_round(*args):
                ran.append(1)
                if len(ran) == settles_after:
                    state["pending"] = []

            with mock.patch.object(ablation, "resolve_round", one_round):
                ablation.resolve_rounds(None, SimpleNamespace(max_rounds=max_rounds), "", {}, [], state, lambda: saved.append(1),
                                        lambda: False)
            self.assertEqual(len(ran), len(saved))
            return len(ran)

        self.assertEqual([4, 3, 0, 1], [rounds_run([1], 0, settles_after=4), rounds_run([1], 3), rounds_run([], 0),
                                        rounds_run([1, 2], 1)])

    def test_a_round_is_announced_with_its_configurations_and_the_rules_they_ablate(self):
        configs = [{"rules": ["a", "b"]}, {"rules": ["c"]}]
        self.assertEqual("[ablation] round 2: 2 configurations, 3 rules", ablation.round_header(2, configs))

    def test_a_recorded_round_settles_its_rules_adds_its_interactions_and_advances(self):
        state = {"round": 1, "settled": {"r0": "zero"}, "interactions": [], "pending": [{"id": "old"}]}
        ablation.record_round(state, {"r1": "moves"}, [(["r1", "r2"], "harm")], [{"id": "next"}])
        self.assertEqual({"round": 2, "settled": {"r0": "zero", "r1": "moves"},
                          "interactions": [{"rules": ["r1", "r2"], "outcome": "harm"}], "pending": [{"id": "next"}]}, state)


if __name__ == "__main__":
    unittest.main()
