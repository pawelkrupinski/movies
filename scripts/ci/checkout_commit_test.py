"""checkout_commit.py's cases, on recorded git and a scripted clock: the attempts, their bounds and the checkout it ends in."""
from __future__ import annotations

import base64
import os
import sys
import unittest
from typing import Iterator, List, Sequence, Set

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE]
import checkout_commit as cc  # noqa: E402

ENV = {"CHECKOUT_TOKEN": "tok", "GITHUB_WORKSPACE": "/ws", "GITHUB_SERVER_URL": "https://github.example",
       "GITHUB_REPOSITORY": "o/r", "GITHUB_REF": "refs/heads/main", "GITHUB_SHA": "abc123"}


class Git:
    def __init__(self, fetch_statuses: Sequence[int] = (0,), **env: str) -> None:
        self.env, self.statuses = {**ENV, **env}, list(fetch_statuses)
        self.disk: Set[str] = set()
        self.commands: List[List[str]] = []
        self.said: List[str] = []
        self.times: Iterator[int] = iter(range(0, 10000, 7))

    def run(self) -> int:
        def run(argv: Sequence[str]) -> int:
            self.commands.append(list(argv))
            return self.statuses.pop(0) if "fetch" in argv else 0
        return cc.checkout(self.env, self.disk.discard, run, lambda argv: "abc123", lambda: float(next(self.times)), self.said.append)

    def fetches(self) -> List[List[str]]:
        return [c for c in self.commands if "fetch" in c]


class CheckoutTest(unittest.TestCase):
    def test_the_workspace_is_emptied_then_a_repository_made_with_the_servers_remote_and_token(self) -> None:
        git = Git()
        git.run()
        self.assertEqual(["find", ".", "-mindepth", "1", "-maxdepth", "1", "-exec", "rm", "-rf", "{}", "+"], git.commands[0])
        self.assertEqual(["git", "remote", "add", "origin", "https://github.example/o/r"], git.commands[3])
        header = "AUTHORIZATION: basic " + base64.b64encode(b"x-access-token:tok").decode()
        self.assertEqual(["git", "config", "--local", "http.https://github.example/.extraheader", header], git.commands[4])

    def test_a_branch_is_fetched_into_its_remote_ref_and_checked_out_by_name(self) -> None:
        git = Git()
        self.assertEqual(0, git.run())
        self.assertEqual(["timeout", "-k", "10", "100", "git", "-c", "protocol.version=2", "fetch", "--no-tags", "--prune",
                          "--no-recurse-submodules", "--depth=1", "origin", "+abc123:refs/remotes/origin/main"], git.fetches()[0])
        self.assertEqual(["git", "checkout", "-q", "--force", "-B", "main", "refs/remotes/origin/main"], git.commands[-1])
        self.assertEqual(["fetched abc123 in 7 s (attempt 1)", "checked out abc123 as main"], git.said)

    def test_a_ref_that_is_no_branch_is_checked_out_detached_at_the_commit(self) -> None:
        git = Git(GITHUB_REF="refs/tags/v1")
        git.run()
        self.assertIn("+abc123:refs/remotes/origin/checkout", git.fetches()[0])
        self.assertEqual(["git", "checkout", "-q", "--force", "--detach", "abc123"], git.commands[-1])
        self.assertEqual("checked out abc123", git.said[-1])

    def test_a_stalled_fetch_is_ended_at_its_bound_and_asked_again(self) -> None:
        git = Git([124, 0], CHECKOUT_ATTEMPT_SECONDS="2")
        self.assertEqual(0, git.run())
        self.assertEqual(["2", "2"], [fetch[3] for fetch in git.fetches()])
        self.assertEqual("::warning::fetch attempt 1 ended after 7 s (exit 124): asking again", git.said[0])
        self.assertIn("(attempt 2)", git.said[1])

    def test_the_third_attempt_runs_under_the_jobs_own_ceiling(self) -> None:
        git = Git([124, 124, 0])
        git.run()
        self.assertEqual(["100", "100", "0"], [fetch[3] for fetch in git.fetches()])

    def test_a_fetch_that_never_succeeds_fails_the_step_naming_the_commit(self) -> None:
        git = Git([128, 128, 128])
        self.assertEqual(128, git.run())
        self.assertEqual(2, len([line for line in git.said if line.startswith("::warning::fetch attempt")]))
        self.assertEqual("::error::could not fetch abc123 (exit 128)", git.said[-1])
        self.assertEqual(3, len(git.fetches()))
        self.assertNotIn(["git", "checkout"], [c[:2] for c in git.commands])

    def test_a_failed_attempt_clears_the_locks_it_may_have_left(self) -> None:
        git = Git([124, 0])
        git.disk.update({"/ws/.git/shallow.lock", "/ws/.git/index.lock"})
        git.run()
        self.assertEqual(set(), git.disk)

    def test_a_setup_command_that_fails_stops_before_any_fetch(self) -> None:
        git = Git()
        failing = cc.checkout(git.env, git.disk.discard, lambda argv: 3 if argv[:2] == ["git", "init"] else 0, lambda argv: "", lambda: 0.0,
                              git.said.append)
        self.assertEqual((3, []), (failing, git.said))


class RefTest(unittest.TestCase):
    def test_target_of(self) -> None:
        self.assertEqual(("feature/x", "refs/remotes/origin/feature/x"), cc.target_of("refs/heads/feature/x"))
        self.assertEqual(("", "refs/remotes/origin/checkout"), cc.target_of("refs/pull/4/merge"))


if __name__ == "__main__":
    unittest.main()
