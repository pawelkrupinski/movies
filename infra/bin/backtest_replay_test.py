"""infra/bin/backtest_replay.py's file handling over the in-memory disk (the real Prometheus is infra/test's RealReplay)."""
import json
import os
import signal
import sys
import tempfile
import unittest
from typing import Set

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import backtest_replay as replay  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_clock import SystemClock  # noqa: E402


class SnapshotAndCopyTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def test_a_snapshot_reads_its_captured_documents(self) -> None:
        self.files.write_text("/snap/pull.json", json.dumps({"min_time": 1, "max_time": 9, "blocks": []}))
        self.files.write_text("/snap/rules.json", json.dumps({"data": {"groups": []}}))
        self.files.write_text("/snap/buildinfo.json", json.dumps({"data": {"version": "2.99.0"}}))
        snapshot = replay.Snapshot("/snap", self.files)
        self.assertEqual(("2.99.0", 9.0, set()), (snapshot.version, snapshot.latest(), snapshot.loaded_alerts()))

    def generation(self, stamp: str, pulled_at: int, end: int, alerts: str) -> None:
        rules = [{"type": "alerting", "name": name, "query": "up"} for name in alerts.split()]
        for name, body in (("pull.json", {"pulled_at": pulled_at, "min_time": 1, "max_time": end, "blocks": []}),
                           ("rules.json", {"data": {"groups": [{"rules": rules}]}}),
                           ("buildinfo.json", {"data": {"version": "2.99.0"}})):
            self.files.write_text("/copy/generations/%s/%s" % (stamp, name), json.dumps(body))

    def loaded(self, stamp: str) -> Set[str]:
        return replay.Snapshot("/copy/generations/" + stamp, self.files).loaded_alerts()

    def test_an_alert_deployed_after_the_blocks_end_is_not_loaded(self) -> None:
        # Alert backtest #163: blocks to 24, pulled at 49; the alert was deployed at 43, after the pull at 25
        self.generation("night-1", 25, 18, "Old")
        self.generation("night-2", 49, 24, "Old DeployedAt43")
        self.assertEqual({"Old"}, self.loaded("night-2"))

    def test_an_alert_is_loaded_once_the_blocks_reach_past_its_deploy(self) -> None:
        self.generation("night-2", 49, 24, "Old DeployedAt43")
        self.generation("night-3", 73, 48, "Old DeployedAt43 DeployedAt60")
        self.assertEqual({"Old", "DeployedAt43"}, self.loaded("night-3"))

    def test_with_no_older_pull_since_the_end_the_snapshots_own_rules_count(self) -> None:
        self.generation("night-1", 25, 18, "Old")
        self.generation("night-3", 73, 48, "Old DeployedAt43")
        self.assertEqual({"Old", "DeployedAt43"}, self.loaded("night-3"))

    def test_a_plain_copy_follows_the_links_so_the_replay_never_writes_into_the_cache(self) -> None:
        # backtest-alerts-local links its cached blocks into the snapshot; the copy must hold the blocks, not the links
        with tempfile.TemporaryDirectory() as scratch:
            cache, source, target = (os.path.join(scratch, name) for name in ("cache", "src", "dst"))
            os.makedirs(os.path.join(cache, "blk"))
            with open(os.path.join(cache, "blk", "meta.json"), "w", encoding="utf-8") as handle:
                handle.write("{}")
            os.makedirs(source)
            os.symlink(os.path.join(cache, "blk"), os.path.join(source, "blk"))
            replay.private_copy(source, target, Files.here(), platform="linux")
            copied = os.path.join(target, "blk")
            self.assertEqual((False, True), (os.path.islink(copied), os.path.isfile(os.path.join(copied, "meta.json"))))

    def test_the_empty_config_is_written_and_a_log_is_read_by_its_last_two_thousand_characters(self) -> None:
        replay._write_empty_config("/w/prometheus.yml", self.files)
        self.assertEqual("global: {}\n", self.files.read_text("/w/prometheus.yml"))
        self.files.write_text("/w/prometheus.log", "x" * 3000 + "end")
        self.assertEqual(("x" * 1997 + "end"), replay._tail("/w/prometheus.log", self.files))

    def test_a_failed_clone_leaves_nothing_at_the_target(self) -> None:
        self.files.write_text("/dst/half", "x")
        self.assertFalse(replay._discard("/dst", self.files))
        self.assertFalse(self.files.exists("/dst"))


class ReplayCleanupTest(unittest.TestCase):
    def test_a_replay_that_cannot_copy_its_snapshot_removes_the_scratch_directory_it_made(self) -> None:
        files = Files.in_memory()
        for name, body in (("pull.json", {"min_time": 1, "max_time": 9, "blocks": []}), ("rules.json", {"data": {"groups": []}}),
                           ("buildinfo.json", {"data": {"version": "2.99.0"}})):
            files.write_text("/snap/" + name, json.dumps(body))
        made = []
        files.make_scratch = lambda prefix, make=files.make_scratch: made.append(make(prefix)) or made[-1]  # type: ignore
        # no /snap/tsdb: `cp` fails with an OSError (not the RuntimeError of a Prometheus that never became ready)
        with self.assertRaises(OSError):
            with replay.Replay(replay.Snapshot("/snap", files), "prometheus", 1, files, SystemClock(), None):  # type: ignore
                pass
        self.assertEqual((1, False), (len(made), files.exists(made[0])))

    def test_a_sigterm_unwinds_the_with_block_and_the_handlers_come_back(self) -> None:
        before = signal.getsignal(signal.SIGTERM)
        with self.assertRaises(SystemExit) as ended:
            with replay.ended_by_signals():
                os.kill(os.getpid(), signal.SIGTERM)
        self.assertEqual((128 + signal.SIGTERM, before), (ended.exception.code, signal.getsignal(signal.SIGTERM)))


if __name__ == "__main__":
    unittest.main()
