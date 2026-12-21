"""What one sbt-warm call decides from what it read (sbt_warm_call): the serve holding a server, whether to fetch the
GitOps manifests, whether a recorded digest moved, the settings a server starts with -- no server, no process.
Run: python3 scripts/lib/sbt_warm/sbt_warm_call_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from sbt_warm.sbt_warm_call import Serving, build_digest, build_paths, digest, needs_gitops, recorded_differs, sbt_job, settings_lines  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class ServingTest(unittest.TestCase):
    def test_the_serving_record_reads_pid_owner_and_the_whole_command(self) -> None:
        self.assertEqual(Serving("12", "34", "web/run 9000; x"), Serving.of("12 34 web/run 9000; x"))
        self.assertEqual(Serving("12", "-", ""), Serving.of("12"))

    def test_a_serve_holds_while_its_sbt_warm_runs_and_its_owner_lives(self) -> None:
        owned, unowned = Serving("12", "34", "run"), Serving("12", "-", "run")
        self.assertTrue(owned.live("python3 scripts/sbt-warm --serve run", owner_alive=True))
        self.assertFalse(owned.live("python3 scripts/sbt-warm --serve run", owner_alive=False))
        self.assertTrue(unowned.live("python3 scripts/sbt-warm --serve run", owner_alive=False))
        self.assertFalse(unowned.live("", owner_alive=True))


class GitopsTest(unittest.TestCase):
    def test_a_test_run_with_no_manifests_fetches_them(self) -> None:
        self.assertTrue(needs_gitops({}, ["web/testOnly x"], present=False, fetchable=True))

    def test_no_fetch_when_present_unfetchable_switched_off_or_no_test_runs(self) -> None:
        self.assertFalse(needs_gitops({}, ["testUnit"], present=True, fetchable=True))
        self.assertFalse(needs_gitops({}, ["testUnit"], present=False, fetchable=False))
        self.assertFalse(needs_gitops({"KINOWO_SBT_WARM_GITOPS": "0"}, ["testUnit"], present=False, fetchable=True))
        self.assertFalse(needs_gitops({}, ["compile"], present=False, fetchable=True))


class RecordedTest(unittest.TestCase):
    def test_only_a_kept_server_with_a_recorded_digest_that_moved_differs(self) -> None:
        self.assertTrue(recorded_differs(False, "a", "b"))
        self.assertFalse(recorded_differs(False, "a", "a"))
        self.assertFalse(recorded_differs(False, "", "b"))
        self.assertFalse(recorded_differs(True, "a", "b"))


class SettingsTest(unittest.TestCase):
    def test_a_server_starts_with_the_kinowo_settings_less_the_tool_knobs(self) -> None:
        env = {"KINOWO_B": "2", "PATH": "/bin", "KINOWO_SBT_WARM_IDLE_MINUTES": "5", "KINOWO_A": "x\ny"}
        self.assertEqual("KINOWO_B=2\nKINOWO_A=x\n", settings_lines(env))

    def test_a_call_is_charged_as_its_job(self) -> None:
        self.assertEqual("testUnit", sbt_job(["testUnit"]))
        self.assertEqual("testOnly", sbt_job(["web/testOnly x"]))
        self.assertEqual("compile", sbt_job(["reload", "web/compile"]))
        self.assertEqual("job", sbt_job(["web/run"]))


class BuildDigestTest(unittest.TestCase):
    """The build definition a kept server loaded, read through the files it is handed."""

    def setUp(self) -> None:
        self.files = Files.in_memory("/r")
        for path, text in (("build.sbt", "b"), ("project/plugins.sbt", "p"), ("project/Deps.scala", "d"),
                           ("project/.hidden.sbt", "h"), ("project/build.properties", "v"), ("project/notes.txt", "n")):
            self.files.write_text(path, text)

    def test_the_build_files_come_in_order_and_a_hidden_or_other_file_is_none_of_them(self) -> None:
        self.assertEqual(["/r/build.sbt", "/r/project/plugins.sbt", "/r/project/Deps.scala", "/r/project/build.properties"],
                         build_paths(self.files, "/r"))

    def test_the_digest_is_the_files_concatenated_and_a_missing_file_adds_nothing(self) -> None:
        self.assertEqual(digest(b"bpdv"), build_digest(self.files, "/r"))
        self.files.remove("project/build.properties")
        self.assertEqual(digest(b"bpd"), build_digest(self.files, "/r"))

    def bare(self) -> Files:
        files = Files.in_memory("/e")
        files.write_text("build.sbt", "b")
        return files

    def test_a_checkout_with_no_project_directory_digests_what_it_has(self) -> None:
        self.assertEqual(digest(b"b"), build_digest(self.bare(), "/e"))


class MeterPollTest(unittest.TestCase):
    def test_the_poll_is_the_environments_else_two_seconds(self) -> None:
        from sbt_warm.sbt_warm_call import meter_poll
        self.assertEqual(2.0, meter_poll({}))
        self.assertEqual(5.0, meter_poll({"KINOWO_CPU_METER_POLL": "5"}))


if __name__ == "__main__":
    unittest.main()
