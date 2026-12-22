#!/usr/bin/env python3
"""mirror_keeper.Keeper.step and THE PORT LOCKS (prod_tunnel.py's header): the keeper never adopts a forward another
caller's lock holds on its port, however well prod answers through it; once that caller frees the port the keeper takes
the lock and keeps it until it closes. No ssh, no mongosh (its ping is `true`), no pause."""
from __future__ import annotations

import io
import os
import sys
import types
import unittest
from unittest import mock
from contextlib import redirect_stderr, redirect_stdout

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from mirror_keeper import Keeper  # noqa: E402
from mirror_settings import Settings  # noqa: E402
from mongo import port_probe, prod_tunnel  # noqa: E402
from seams.tool_locks import InMemoryLockTable, Locks  # noqa: E402

PORT = "27150"


class ParentGoneTest(unittest.TestCase):
    def test_a_parent_pid_reused_by_another_users_process_reads_as_gone(self) -> None:
        # os.kill answers EPERM for it: alive to a permission-blind check, but not our parent any more
        settings = Settings({}, "mongodb://u:p@h/x", "mongodb://127.0.0.1:28017/y", 424242, "", port_probe.OpenPorts(set()),
                            Locks(InMemoryLockTable()))
        with mock.patch("os.kill", side_effect=PermissionError(1, "Operation not permitted")):
            self.assertTrue(settings.parent_gone())
        with mock.patch("os.kill", return_value=None):
            self.assertFalse(settings.parent_gone())


class MissingMongoshTest(unittest.TestCase):
    """A mongosh that cannot start raises, as subprocess.run did; it is not "no answer" nor "no databases"."""

    def test_the_databases_listing_raises_rather_than_reading_a_missing_mongosh_as_no_databases(self) -> None:
        import mirror
        settings = types.SimpleNamespace(env={}, mongosh=lambda *args: ["/nonexistent/mongosh-at.sh", *args])
        with self.assertRaises(FileNotFoundError):
            mirror.Parent.listed_databases(types.SimpleNamespace(settings=settings))  # pyright: ignore[reportArgumentType]

    def test_the_tunnel_s_ping_raises_rather_than_reading_a_missing_mongosh_as_no_answer(self) -> None:
        probe = port_probe.OpenPorts({PORT})
        tunnel = prod_tunnel.ProdTunnel("mirror", f"mongodb://u:p@127.0.0.1:{PORT}/kinowo", {}, ["/nonexistent/mongosh-at.sh"],
                                        lambda _s: None, probe, Locks(InMemoryLockTable()))
        with self.assertRaises(FileNotFoundError):
            tunnel.answers()


class DatabaseSelectionTest(unittest.TestCase):
    def test_the_databases_the_environment_names_are_mirrored_comma_or_space_separated(self) -> None:
        import mirror
        parent = types.SimpleNamespace(settings=types.SimpleNamespace(env={"KINOWO_MIRROR_DBS": "kinowo,kinowo_uk kinowo_us"}))
        self.assertEqual(["kinowo", "kinowo_uk", "kinowo_us"],
                         mirror.Parent.configured_databases(parent))  # pyright: ignore[reportArgumentType]
        self.assertEqual([], mirror.Parent.configured_databases(types.SimpleNamespace(settings=types.SimpleNamespace(env={}))))  # pyright: ignore[reportArgumentType]

    def test_the_last_line_mongosh_printed_lists_the_databases(self) -> None:
        import mirror
        self.assertEqual([["kinowo", "kinowo_uk"], []],
                         [mirror.last_line_words("Warning: noise\nkinowo kinowo_uk\n"), mirror.last_line_words("")])

    def test_the_supervise_role_is_told_whether_to_reseed(self) -> None:
        import mirror
        for force, flag in ((True, "1"), (False, "0")):
            parent = types.SimpleNamespace(force=force, spawn=lambda *argv: argv)
            self.assertEqual([("--supervise", "kinowo", flag)], mirror.Parent.spawn_supervisors(parent, ["kinowo"]))  # pyright: ignore[reportArgumentType]

    def test_the_targets_file_goes_in_tmpdir_else_tmp(self) -> None:
        import mirror
        for env, parent in (({"TMPDIR": "/scratch"}, "/scratch"), ({}, "/tmp")):
            self.assertEqual(parent, mirror.Parent.temporary_parent(types.SimpleNamespace(settings=types.SimpleNamespace(env=env))))  # pyright: ignore[reportArgumentType]


class KeeperLockTest(unittest.TestCase):
    def setUp(self) -> None:
        self.table = InMemoryLockTable()
        self.other = Locks(self.table)
        self.mine = Locks(self.table)
        probe = port_probe.OpenPorts({PORT})  # a forward listens there, prod answering through it
        source = f"mongodb://u:p@127.0.0.1:{PORT}/kinowo"
        settings = Settings({}, source, "mongodb://127.0.0.1:28017/kinowo_prod_mirror", None, "", probe, self.mine)
        self.keeper = Keeper(settings)
        self.keeper.tunnel = prod_tunnel.ProdTunnel("mirror", source, {}, ["true"], lambda _s: None, probe, self.mine)

    def step(self) -> str:
        out = io.StringIO()
        with redirect_stdout(out), redirect_stderr(out):
            self.keeper.step()
        return out.getvalue()

    def test_a_forward_held_by_another_callers_lock_is_never_adopted(self) -> None:
        self.assertTrue(self.other.take(PORT))
        said = self.step()
        self.assertIn(f":{PORT} belongs to another caller's prod tunnel", said)
        self.assertIn("tunnel keeper: attempt 1 failed", said)
        self.assertEqual(1, self.keeper.failures)
        self.assertFalse(self.keeper.tunnel.alive())

    def test_the_keeper_takes_the_port_once_freed_and_holds_it_until_it_closes(self) -> None:
        self.assertTrue(self.other.take(PORT))
        self.step()
        self.other.give(PORT)
        self.assertIn("prod answers again after 1 failed attempt(s)", self.step())
        self.assertEqual(0, self.keeper.failures)
        self.assertTrue(self.other.busy(PORT))
        self.keeper.tunnel.close()
        self.assertFalse(self.other.busy(PORT))


if __name__ == "__main__":
    unittest.main()
