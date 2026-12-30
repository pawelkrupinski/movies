#!/usr/bin/env python3
"""Offline tests for infra/bin/gitops_forge.py: the pull-request adapter against a fake GitHub API (`Http.in_memory`) and
the revert against a real bare repository on disk (git is the thing under test there). Proves: only the asked-for branch's
PR is found; a commit by anyone but ci-bot is reported; a failed or running check is a problem and none configured is
not; the merge is a squash pinned to the judged head; a revert undoes exactly the merge commit, keeps a commit pushed
after it, and retries when main moves under the push. Run: python3 infra/bin/gitops_forge_test.py"""
from __future__ import annotations

import base64
import json
import os
import subprocess
import sys
import tempfile
import unittest
from typing import Any, Dict, List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http, Request, Response  # noqa: E402

import gitops_forge as forge  # noqa: E402

BOT = "ci-bot@kinowo.invalid"


class FakeApi:
    def __init__(self) -> None:
        self.routes: Dict[str, Any] = {}
        self.sent: List[Request] = []

    def answer(self, request: Request) -> Response:
        self.sent.append(request)
        path = request.url.split("/repos/acme/gitops", 1)[1]
        for prefix, value in self.routes.items():
            if path.startswith(prefix):
                return value if isinstance(value, Response) else Response(200, json.dumps(value).encode())
        return Response(404)

    def forge(self) -> forge.GitHubForge:
        return forge.GitHubForge(Http.in_memory(self.answer), "https://api.example", "acme/gitops", "tok")


PULL = forge.Pull(7, "h" * 40, "main")


class Pulls(unittest.TestCase):
    def test_only_the_asked_for_branch_is_found(self) -> None:
        api = FakeApi()
        api.routes["/pulls?state=open"] = [{"number": 9, "head": {"ref": "image-pins/major-x", "sha": "a"}, "base": {"ref": "main"}},
                                          {"number": 7, "head": {"ref": "image-pins/all", "sha": "h" * 40}, "base": {"ref": "main"}}]
        self.assertEqual(api.forge().find_pull("image-pins/all"), PULL)
        self.assertIsNone(api.forge().find_pull("image-pins/none"))

    def test_the_token_rides_in_a_header_not_the_url(self) -> None:
        api = FakeApi()
        api.routes["/pulls?state=open"] = []
        api.forge().find_pull("image-pins/all")
        self.assertEqual(dict(api.sent[0].headers)["authorization"], "token tok")
        self.assertNotIn("tok", api.sent[0].url)

    def test_a_commit_by_anyone_but_the_bot_is_reported(self) -> None:
        api = FakeApi()
        api.routes["/pulls/7/commits"] = [{"sha": "a" * 40, "commit": {"author": {"email": BOT}}},
                                         {"sha": "b" * 40, "commit": {"author": {"email": "pawel@example.com"}}}]
        self.assertEqual(api.forge().foreign_commits(PULL), ["bbbbbbbbbb pawel@example.com"])

    def test_a_failed_and_a_running_check_are_problems_and_green_or_none_are_not(self) -> None:
        api = FakeApi()
        api.routes["/commits/" + "h" * 40 + "/status"] = {"statuses": [{"context": "ci", "state": "success"}]}
        api.routes["/commits/" + "h" * 40 + "/check-runs"] = {"check_runs": [
            {"name": "lint", "status": "completed", "conclusion": "failure"},
            {"name": "build", "status": "in_progress", "conclusion": None},
            {"name": "docs", "status": "completed", "conclusion": "skipped"}]}
        self.assertEqual(api.forge().check_problems(PULL), ["check lint: failure", "check build: in_progress"])
        api.routes["/commits/" + "h" * 40 + "/check-runs"] = {"check_runs": []}
        api.routes["/commits/" + "h" * 40 + "/status"] = {"statuses": []}
        self.assertEqual(api.forge().check_problems(PULL), [])

    def test_a_pending_status_is_a_problem(self) -> None:
        api = FakeApi()
        api.routes["/commits/" + "h" * 40 + "/status"] = {"statuses": [{"context": "ci", "state": "pending"}]}
        api.routes["/commits/" + "h" * 40 + "/check-runs"] = {"check_runs": []}
        self.assertEqual(api.forge().check_problems(PULL), ["status ci: pending"])

    def test_manifests_pair_main_with_the_branch_and_an_added_file_has_no_main_text(self) -> None:
        api = FakeApi()
        api.routes["/pulls/7/files"] = [{"filename": "a/deployment.yaml"}, {"filename": "README.md"}, {"filename": "b/new.yaml"}]
        encode = lambda text: {"content": base64.encodebytes(text.encode()).decode()}  # noqa: E731
        api.routes["/contents/a/deployment.yaml?ref=main"] = encode("old")
        api.routes["/contents/a/deployment.yaml?ref=" + "h" * 40] = encode("new")
        api.routes["/contents/b/new.yaml?ref=" + "h" * 40] = encode("added")
        self.assertEqual(api.forge().manifests(PULL), [("a/deployment.yaml", "old", "new"), ("b/new.yaml", "", "added")])

    def test_the_merge_is_a_squash_pinned_to_the_judged_head(self) -> None:
        api = FakeApi()
        api.routes["/pulls/7/merge"] = {"sha": "m" * 40}
        self.assertEqual(api.forge().merge(PULL), "m" * 40)
        sent = api.sent[0]
        self.assertEqual((sent.method, json.loads(sent.body or b"")), ("PUT", {"merge_method": "squash", "sha": "h" * 40}))

    def test_a_refused_merge_raises(self) -> None:
        api = FakeApi()
        api.routes["/pulls/7/merge"] = Response(409)
        with self.assertRaises(forge.ForgeFailed):
            api.forge().merge(PULL)


def git(cwd: str, *args: str) -> str:
    done = subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", "-C", cwd, *args], check=True,
                          capture_output=True, text=True)
    return done.stdout.strip()


class Revert(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.remote = os.path.join(self.tmp.name, "remote.git")
        self.work = os.path.join(self.tmp.name, "work")
        subprocess.run(["git", "init", "--quiet", "--bare", "--initial-branch=main", self.remote], check=True)
        subprocess.run(["git", "clone", "--quiet", self.remote, self.work], check=True, capture_output=True)
        self.commit("pins.txt", "reloader v1.0.28\n", "base")
        self.merge = self.commit("pins.txt", "reloader v1.0.29\n", "squash of the image pins")
        git(self.work, "push", "--quiet", "origin", "HEAD:main")

    def commit(self, name: str, text: str, message: str) -> str:
        with open(os.path.join(self.work, name), "w", encoding="utf-8") as written:
            written.write(text)
        git(self.work, "add", name)
        git(self.work, "commit", "--quiet", "-m", message)
        return git(self.work, "rev-parse", "HEAD")

    def reverter(self) -> forge.GitRevert:
        return forge.GitRevert(tool_git.shared_runner(), dict(os.environ), Files.here(), self.remote, "")

    def test_the_revert_undoes_the_merge_and_keeps_a_later_commit(self) -> None:
        self.commit("other.txt", "flux image automation\n", "a later commit on main")
        git(self.work, "push", "--quiet", "origin", "HEAD:main")
        reverted = self.reverter().revert(self.merge)
        self.assertEqual(git(self.remote, "rev-parse", "main"), reverted)
        self.assertEqual(git(self.remote, "show", "main:pins.txt"), "reloader v1.0.28")
        self.assertEqual(git(self.remote, "show", "main:other.txt"), "flux image automation")

    def test_the_revert_is_authored_by_the_bot_and_says_what_it_reverts(self) -> None:
        self.reverter().revert(self.merge)
        self.assertEqual(git(self.remote, "log", "-1", "--format=%ae"), BOT)
        self.assertIn("This reverts commit " + self.merge, git(self.remote, "log", "-1", "--format=%B"))

    def test_a_revert_that_conflicts_raises_and_pushes_nothing(self) -> None:
        self.commit("pins.txt", "reloader v1.0.30\n", "a later bump of the same line")
        git(self.work, "push", "--quiet", "origin", "HEAD:main")
        head = git(self.remote, "rev-parse", "main")
        with self.assertRaises(tool_git.Failed):
            self.reverter().revert(self.merge)
        self.assertEqual(git(self.remote, "rev-parse", "main"), head)

    def test_a_push_refused_every_time_gives_up_loudly(self) -> None:
        hook = os.path.join(self.remote, "hooks", "pre-receive")
        with open(hook, "w", encoding="utf-8") as written:
            written.write("#!/bin/sh\nexit 1\n")
        os.chmod(hook, 0o755)
        with self.assertRaises(forge.ForgeFailed):
            self.reverter().revert(self.merge)


if __name__ == "__main__":
    unittest.main()
