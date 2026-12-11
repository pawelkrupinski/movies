#!/usr/bin/env python3
"""The pure decisions split out of effectful tools (mixed-py batch 32): the push hook's blocked and clear notes, a kept
JVM's streamed output and its exit marker, the zones step's vault keys, ssh-keyscan's host keys, what names a bash script
and the staged-closures report.
Run: python3 scripts/lib/mixed_py_32_test.py"""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest
from typing import Any

LIB = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, LIB)
sys.path.insert(0, os.path.join(LIB, "processes"))
from identity_tooling.ci import kept_jvm_call  # noqa: E402
from pre_push_hook import pre_push_run  # noqa: E402
from script_tests.select import script_tests_floor  # noqa: E402

BIN = os.path.join(os.path.dirname(os.path.dirname(LIB)), "infra", "bin")


def loaded(name: str, file: str) -> Any:
    """An infra tool's module, loaded by its path (its directory is no package; some tools have no extension)."""
    sys.path.insert(0, BIN)
    loader = importlib.machinery.SourceFileLoader(name, os.path.join(BIN, file))
    spec = importlib.util.spec_from_loader(name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class PushVerdictNotesTest(unittest.TestCase):
    def test_a_block_names_the_failed_checks_and_the_bypass_after_the_baseline_note(self) -> None:
        self.assertEqual(['blocked by: a b (7s). Fix, or bypass with PREPUSH_SKIP="a b" / --no-verify.'],
                         pre_push_run.blocked_notes(["a", "b"], 7, ""))
        self.assertEqual(["red since x", 'blocked by: a (1s). Fix, or bypass with PREPUSH_SKIP="a" / --no-verify.'],
                         pre_push_run.blocked_notes(["a"], 1, "red since x"))

    def test_a_pass_says_clear_and_names_the_known_red_when_main_has_one(self) -> None:
        self.assertEqual("all clear (3s)", pre_push_run.clear_note([], 3))
        self.assertEqual("all clear but main's own known red: x y (3s)", pre_push_run.clear_note(["x", "y"], 3))


class StreamedTest(unittest.TestCase):
    def test_text_is_shown_but_the_last_bytes_a_marker_could_begin_in_are_kept(self) -> None:
        shown, kept, status = kept_jvm_call.streamed(b"hello world")
        self.assertEqual((b"hello ", b"world", None), (shown, kept, status))

    def test_the_marker_ends_the_stream_with_its_exit_code(self) -> None:
        self.assertEqual((b"out", b"", 3), kept_jvm_call.streamed(b"out\0EXIT 3\nrest"))
        self.assertEqual((b"", b"", 1), kept_jvm_call.streamed(b"\0EXIT \n"))

    def test_a_short_chunk_is_all_kept(self) -> None:
        self.assertEqual((b"", b"ab", None), kept_jvm_call.streamed(b"ab"))


class ZonesRunEnvTest(unittest.TestCase):
    edge = loaded("cloudflare_ci_edge_allow", "cloudflare_ci_edge_allow.py")

    def test_with_the_key_in_the_vault_both_keys_are_asked_for(self) -> None:
        keys, env = self.edge.zones_run_env(False, True, {"A": "1"})
        self.assertEqual((["CLOUDFLARE_API_TOKEN", "EDGE_CHECK_KEY"], {"A": "1", "DRY_RUN": "0"}), (keys, env))

    def test_without_it_the_token_alone_and_a_placeholder_key(self) -> None:
        keys, env = self.edge.zones_run_env(True, False, {})
        self.assertEqual((["CLOUDFLARE_API_TOKEN"], {"DRY_RUN": "1", "EDGE_CHECK_KEY": "dry-run-placeholder"}), (keys, env))


class KeyscanTest(unittest.TestCase):
    flux = loaded("flux_rotate_deploy_keys", "flux_rotate_deploy_keys.py")

    def test_comments_are_dropped_and_the_github_keys_kept(self) -> None:
        text = "# github.com:22\ngithub.com ssh-ed25519 AAA\ngithub.com ssh-rsa BBB\n"
        self.assertEqual(["github.com ssh-ed25519 AAA", "github.com ssh-rsa BBB"], self.flux.keyscan_lines(text, "n1"))

    def test_no_github_key_is_a_stop_naming_the_scanner(self) -> None:
        with self.assertRaises(self.flux.Stop) as raised:
            self.flux.keyscan_lines("# only a comment\n", "n1")
        self.assertIn("from n1 returned no host keys", str(raised.exception))

    def test_the_fingerprint_is_the_second_word_or_empty(self) -> None:
        self.assertEqual("SHA256:x", self.flux.second_word(["256", "SHA256:x", "c"]))
        self.assertEqual("", self.flux.second_word(["256"]))


class BashNamedTest(unittest.TestCase):
    def test_a_sh_is_bash_without_reading_and_a_dotted_name_is_not(self) -> None:
        def unread() -> list[str]:
            raise AssertionError("read")
        self.assertTrue(script_tests_floor.is_bash_named("a.sh", unread))
        self.assertFalse(script_tests_floor.is_bash_named("a.py", unread))

    def test_an_extensionless_file_is_bash_by_its_shebang(self) -> None:
        self.assertTrue(script_tests_floor.is_bash_named("tool", lambda: ["#!/usr/bin/env bash"]))
        self.assertFalse(script_tests_floor.is_bash_named("tool", lambda: ["#!/usr/bin/env python3"]))
        self.assertFalse(script_tests_floor.is_bash_named("tool", lambda: []))


class StagedReportTest(unittest.TestCase):
    stage = loaded("stage_nixos_closures", "stage-nixos-closures")

    def test_every_host_current_says_so_and_exits_clean(self) -> None:
        shown, code = self.stage.report_lines([("h", "10.0.0.1", "already running", "/p", {"eval": 1.0})])
        self.assertEqual(0, code)
        self.assertTrue(shown[0].startswith("  CURRENT      h"))
        self.assertEqual("\nevery host is already running the closure this tree declares.", shown[-1])

    def test_a_failed_host_exits_one_with_the_count(self) -> None:
        shown, code = self.stage.report_lines([("h", None, "build failed", "boom", {})])
        self.assertEqual(1, code)
        self.assertIn("1 host(s) could not be staged", shown[-1])


if __name__ == "__main__":
    unittest.main()
