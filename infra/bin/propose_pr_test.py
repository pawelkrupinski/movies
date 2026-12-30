#!/usr/bin/env python3
"""infra/bin/propose-pr, black-box (cli_harness), offline: a bare repository stands in for the forge's git (a global
`url.insteadOf` sends the http remote to it, so the tool's own auth is untouched) and a fake pulls API on a local port
records what it is asked. Proves: the first run pushes the branch as ci-bot and opens the PR against main; the next
updates that PR in place; a branch carrying someone else's commit is left alone; a shallow checkout (fetch-gitops'
depth 1) is no false alarm; a branch list that cannot be read fails the run instead of overwriting the branch; an
empty patch proposes nothing. No network beyond 127.0.0.1; never GitHub. The same cases hold the shell tool and its
Python rewrite. Run: python3 infra/bin/propose_pr_test.py"""
from __future__ import annotations

import json
import os
import shutil
import sys
import threading
import unittest
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from typing import Any, Dict, List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                                "scripts", "lib"))
from harness import cli_harness  # noqa: E402

REPO = "acme/gitops"
BRANCH = "image-pins/all"
BOT = "ci-bot@kinowo.invalid"
PATCH = "--- a/app.yaml\n+++ b/app.yaml\n@@ -1 +1 @@\n-image: acme/tool:v1.0.0\n+image: acme/tool:v1.2.0\n"


class FakePulls:
    """The forge's pulls API: GET lists the PRs it holds (an unfiltered list is its first page of 50 other PRs), POST
    opens #7, PATCH answers; every call recorded."""

    def __init__(self) -> None:
        self.calls: List[Dict[str, Any]] = []
        self.pulls: List[Dict[str, Any]] = []
        fake = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *_: Any) -> None:
                pass

            def do_GET(self) -> None:
                fake.answer(self)

            do_POST = do_PATCH = do_GET

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.url = "http://127.0.0.1:%d" % self.server.server_address[1]

    def close(self) -> None:
        self.server.shutdown()
        self.server.server_close()

    def answer(self, handler: BaseHTTPRequestHandler) -> None:
        length = int(handler.headers.get("Content-Length") or 0)
        body = json.loads(handler.rfile.read(length)) if length else None
        self.calls.append({"method": handler.command, "path": handler.path, "auth": handler.headers.get("Authorization"),
                           "body": body})
        query = urllib.parse.parse_qs(urllib.parse.urlparse(handler.path).query)
        if handler.command == "POST":
            self.pulls.append({"number": 7, "head": {"ref": body["head"]}})
            reply: Any = {"number": 7}
        elif handler.command == "PATCH":
            reply = {"number": 7}
        elif "head" in query:
            reply = [p for p in self.pulls if query["head"] == ["acme:" + p["head"]["ref"]]]
        else:
            reply = [{"number": 100 + i, "head": {"ref": "other-%d" % i}} for i in range(50)]
        data = json.dumps(reply).encode()
        handler.send_response(200)
        handler.send_header("Content-Length", str(len(data)))
        handler.end_headers()
        handler.wfile.write(data)

    def of(self, method: str) -> List[Dict[str, Any]]:
        return [c for c in self.calls if c["method"] == method]


class ProposePrTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("infra/bin/propose_pr.py", "infra/bin/propose-pr")

    def setUp(self) -> None:
        super().setUp()
        self.api = FakePulls()
        self.addCleanup(self.api.close)
        self.forge = self.repo(f"forge/{REPO}.git", "--bare", "-b", "main")
        self.write("gitconfig", f'[url "file://{self.path("forge")}/"]\n\tinsteadOf = {self.api.url}/\n'
                                '[protocol "file"]\n\tallow = always\n')
        self.seed = self.path("seed")
        self.git(self.work, "clone", "-q", f"file://{self.forge}", "seed")
        self.git(self.seed, "-c", "user.email=p@x", "commit", "-q", "--allow-empty", "-m", "older history")
        self.write("seed/app.yaml", "image: acme/tool:v1.0.0\n")
        self.git(self.seed, "add", "app.yaml")
        self.git(self.seed, "-c", "user.email=p@x", "commit", "-q", "-m", "base")
        self.git(self.seed, "push", "-q", "origin", "main")
        self.write("out/changes.patch", PATCH)
        self.write("out/title", "Image pins: tool v1.2.0\n")
        self.write("out/body.md", "the body\n")
        self.clone_checkout()

    def clone_checkout(self) -> None:
        shutil.rmtree(self.path("checkout"), ignore_errors=True)
        self.git(self.work, "clone", "-q", "--depth", "1", f"file://{self.forge}", "checkout")

    def propose(self, server: Optional[str] = None) -> cli_harness.Done:
        env = {"GITHUB_ACTIONS": None, "GITHUB_SERVER_URL": server or self.api.url, "GITHUB_API_URL": self.api.url,
               "GITHUB_REPOSITORY": "other/repo", "PROPOSE_TOKEN": "s3cret", "GIT_CONFIG_GLOBAL": self.path("gitconfig")}
        return self.run_tool("-C", self.path("checkout"), "--repo", REPO, "--branch", BRANCH, self.path("out"), env=env)

    def remote(self, *args: str) -> str:
        return self.git(self.forge, *args)

    def test_the_first_run_pushes_the_branch_as_ci_bot_and_opens_the_pr_against_main(self) -> None:
        done = self.propose()
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(BOT, self.remote("log", "-1", "--format=%ae", BRANCH))
        self.assertEqual(self.remote("rev-parse", "main"), self.remote("rev-parse", BRANCH + "~1"))
        self.assertEqual("image: acme/tool:v1.2.0", self.remote("show", BRANCH + ":app.yaml"))
        post = self.api.of("POST")[0]
        self.assertEqual("/repos/acme/gitops/pulls", post["path"])
        self.assertEqual({"title": "Image pins: tool v1.2.0", "body": "the body\n", "head": BRANCH, "base": "main"},
                         post["body"])
        self.assertEqual("token s3cret", post["auth"])
        self.assertIn("opened PR #7", done.stdout)

    def test_a_week_later_the_open_pr_is_updated_in_place_and_the_branch_rebuilt_on_the_new_main(self) -> None:
        self.assertEqual(0, self.propose().code)
        self.git(self.seed, "-c", "user.email=p@x", "commit", "-q", "--allow-empty", "-m", "main moves on")
        self.git(self.seed, "push", "-q", "origin", "main")
        self.clone_checkout()
        done = self.propose()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("updated PR #7", done.stdout)
        self.assertEqual(1, len(self.api.of("POST")))
        self.assertTrue(self.api.of("PATCH")[0]["path"].endswith("/repos/acme/gitops/pulls/7"))
        self.assertEqual(self.remote("rev-parse", "main"), self.remote("rev-parse", BRANCH + "~1"))

    def person_commits_to_the_branch(self) -> str:
        self.git(self.work, "clone", "-q", "-b", BRANCH, f"file://{self.forge}", "person")
        self.git(self.path("person"), "-c", "user.email=p@x", "commit", "-q", "--allow-empty", "-m", "drop one bump")
        self.git(self.path("person"), "push", "-q", "origin", BRANCH)
        return self.remote("rev-parse", BRANCH)

    def test_a_branch_with_someone_elses_commit_is_left_alone(self) -> None:
        self.assertEqual(0, self.propose().code)
        before = self.person_commits_to_the_branch()
        self.clone_checkout()
        done = self.propose()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("left it alone", done.stdout)
        self.assertEqual(before, self.remote("rev-parse", BRANCH))

    def test_an_unreadable_branch_list_fails_the_run_and_never_overwrites_the_branch(self) -> None:
        self.assertEqual(0, self.propose().code)
        before = self.person_commits_to_the_branch()
        self.clone_checkout()
        done = self.propose(server="http://127.0.0.1:9")  # the forge down: nothing listens there
        self.assertNotEqual(0, done.code, done.output)
        self.assertEqual(before, self.remote("rev-parse", BRANCH))

    def test_an_empty_patch_proposes_nothing(self) -> None:
        self.write("out/changes.patch", "")
        done = self.propose()
        self.assertEqual("nothing to propose\n", done.stdout)
        self.assertEqual([], self.api.calls)

    def test_each_proposal_of_a_prefix_is_its_own_branch_on_main(self) -> None:
        """A newer major per component (image_pins.write_majors): <dir>/<name>/ becomes <prefix><name>, each one
        commit on main -- never on the branch proposed before it in the same checkout."""
        self.assertEqual(0, self.propose().code)
        for name, tag in (("headlamp", "v1.0.0"), ("reloader", "v2.0.0")):
            self.write(f"major/{name}/changes.patch", PATCH.replace("v1.2.0", tag + "-" + name))
            self.write(f"major/{name}/title", f"Major: {name} {tag}\n")
            self.write(f"major/{name}/body.md", f"{name} body\n")
        env = {"GITHUB_ACTIONS": None, "GITHUB_SERVER_URL": self.api.url, "GITHUB_API_URL": self.api.url,
               "PROPOSE_TOKEN": "s3cret", "GIT_CONFIG_GLOBAL": self.path("gitconfig")}
        done = self.run_tool("-C", self.path("checkout"), "--repo", REPO, "--branch-prefix", "image-pins/major-",
                             self.path("major"), env=env)
        self.assertEqual(0, done.code, done.output)
        for name, tag in (("headlamp", "v1.0.0"), ("reloader", "v2.0.0")):
            branch = "image-pins/major-" + name
            self.assertEqual(self.remote("rev-parse", "main"), self.remote("rev-parse", branch + "~1"))
            self.assertEqual(f"image: acme/tool:{tag}-{name}", self.remote("show", branch + ":app.yaml"))
        self.assertEqual(["Major: headlamp v1.0.0", "Major: reloader v2.0.0"],
                         [c["body"]["title"] for c in self.api.of("POST")[1:]])

    def test_a_prefix_with_no_proposals_proposes_nothing(self) -> None:
        env = {"GITHUB_ACTIONS": None, "GITHUB_SERVER_URL": self.api.url, "GITHUB_API_URL": self.api.url,
               "PROPOSE_TOKEN": "s3cret", "GIT_CONFIG_GLOBAL": self.path("gitconfig")}
        done = self.run_tool("-C", self.path("checkout"), "--repo", REPO, "--branch-prefix", "image-pins/major-",
                             self.path("no-majors"), env=env)
        self.assertEqual((0, "nothing to propose\n"), (done.code, done.stdout), done.output)
        self.assertEqual([], self.api.calls)

    def test_a_dirty_checkout_outside_ci_is_not_discarded(self) -> None:
        self.write("checkout/app.yaml", "image: scribbled\n")
        done = self.propose()
        self.assertEqual(1, done.code, done.output)
        self.assertIn("uncommitted changes", done.stderr)


if __name__ == "__main__":
    unittest.main()
