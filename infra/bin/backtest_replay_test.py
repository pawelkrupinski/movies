"""infra/bin/backtest_replay.py's file handling over the in-memory disk (the real Prometheus is infra/test's RealReplay)."""
import json
import os
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import backtest_replay as replay  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class SnapshotAndCopyTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()

    def test_a_snapshot_reads_its_captured_documents(self) -> None:
        self.files.write_text("/snap/pull.json", json.dumps({"min_time": 1, "max_time": 9, "blocks": []}))
        self.files.write_text("/snap/rules.json", json.dumps({"data": {"groups": []}}))
        self.files.write_text("/snap/buildinfo.json", json.dumps({"data": {"version": "2.99.0"}}))
        snapshot = replay.Snapshot("/snap", self.files)
        self.assertEqual(("2.99.0", 9.0, set()), (snapshot.version, snapshot.latest(), snapshot.loaded_alerts()))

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


if __name__ == "__main__":
    unittest.main()
