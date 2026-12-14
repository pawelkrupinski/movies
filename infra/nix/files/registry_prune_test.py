#!/usr/bin/env python3
"""infra/nix/files/registry-prune, black-box, against a fake registry: a local HTTP server answering the Docker Registry
v2 calls it makes (catalog, tags, manifest digests, manifest deletes), over a storage directory whose tag links carry the
push times. Passed unchanged on the bash script and on its Python rewrite.
Run: python3 infra/nix/files/registry_prune_test.py"""
from __future__ import annotations

import json
import os
import re
import subprocess
import sys
import unittest
from typing import Dict, List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..", "..", "scripts", "lib"))
from harness import cli_harness  # noqa: E402
from harness.cli_harness import Done, ToolCase  # noqa: E402

REGISTRY = r'''import json, os, sys
from http.server import BaseHTTPRequestHandler, HTTPServer
state_file, port_file = sys.argv[1], sys.argv[2]
fail_once = state_file + ".fail-once"
def load():
    with open(state_file) as f: return json.load(f)
def save(state):
    with open(state_file, "w") as f: json.dump(state, f)
class Registry(BaseHTTPRequestHandler):
    def log_message(self, *args): pass
    def answer(self, status, body=b"", headers=()):
        self.send_response(status)
        for k, v in headers: self.send_header(k, v)
        self.send_header("Content-Length", str(len(body))); self.end_headers()
        if self.command != "HEAD": self.wfile.write(body)
    def manifest(self):
        parts = self.path.split("?")[0].split("/")  # /v2/<repo>/manifests/<ref>
        return parts[2], parts[4]
    def do_GET(self):
        state = load(); path = self.path.split("?")[0]
        if path == "/v2/_catalog":
            return self.answer(200, json.dumps({"repositories": sorted(state)}).encode())
        if path.endswith("/tags/list"):
            repo = path.split("/")[2]
            return self.answer(200, json.dumps({"name": repo, "tags": sorted(state.get(repo, {}))}).encode())
        if "/manifests/" in path:
            repo, ref = self.manifest(); tags = state.get(repo, {})
            if self.command == "HEAD" and os.path.exists(fail_once) and open(fail_once).read().strip() == ref:
                os.remove(fail_once); return self.answer(500)  # one transient registry error on this tag
            digest = tags.get(ref) or (ref if ref in tags.values() else None)
            return self.answer(200, b"{}", [("Docker-Content-Digest", digest)]) if digest else self.answer(404)
        self.answer(404)
    do_HEAD = do_GET
    def do_DELETE(self):
        state = load(); repo, ref = self.manifest(); tags = state.get(repo, {})
        if ref not in tags.values(): return self.answer(404)
        state[repo] = {t: d for t, d in tags.items() if d != ref}; save(state)
        self.answer(202)
server = HTTPServer(("127.0.0.1", 0), Registry)
with open(port_file + ".tmp", "w") as f: f.write(str(server.server_address[1]))
os.rename(port_file + ".tmp", port_file)
server.serve_forever()
'''
SHA_A, SHA_B, SHA_C = "a" * 40, "b" * 40, "c" * 40
MAIN_1, MAIN_2, MAIN_3 = "main-20261105040000-1111111", "main-20261106040000-2222222", "main-20261107030000-3333333"


class RegistryPruneCase(ToolCase):
    TOOL = cli_harness.tool_path("infra/nix/files/registry-prune.py", "infra/nix/files/registry-prune.sh")

    def setUp(self) -> None:
        super().setUp()
        self.state_file = self.write("state.json", "{}")
        self.storage = self.path("storage")
        server = self.write("registry.py", REGISTRY)
        self.server = subprocess.Popen([sys.executable, "-I", "-B", server, self.state_file, self.path("port")],
                                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.addCleanup(lambda: (self.server.kill(), self.server.wait()))
        self.assertTrue(cli_harness.wait_until(lambda: os.path.exists(self.path("port"))), "the fake registry never listened")
        self.api = f"http://127.0.0.1:{self.read('port')}/v2"

    def state(self, repositories: Dict[str, Dict[str, str]]) -> None:
        self.write("state.json", json.dumps(repositories))

    def tags(self, repo: str) -> List[str]:
        with open(self.state_file) as f:
            return sorted(json.load(f).get(repo, {}))

    def pushed(self, repo: str, tag: str, minutes_ago: int) -> None:
        """The tag link the registry writes at a push, dated then."""
        link = os.path.join(self.storage, "docker/registry/v2/repositories", repo, "_manifests/tags", tag, "current/link")
        os.makedirs(os.path.dirname(link), exist_ok=True)
        open(link, "w").close()
        then = os.stat(link).st_mtime - 60 * minutes_ago  # from the link just made: no clock read
        os.utime(link, (then, then))

    def prune(self, keep: int = 2, api: str = "") -> Done:
        return self.run_tool(api or self.api, str(keep), self.storage, "1440")

    @staticmethod
    def said(text: str) -> str:
        """Output with every run of blanks one space (`wc -l` pads its count on macOS)."""
        return re.sub(r"[ \t]+", " ", text)


class PruneTest(RegistryPruneCase):
    def setUp(self) -> None:
        super().setUp()
        self.state({"movies-worker": {
            MAIN_1: "sha256:old1", MAIN_2: "sha256:new1", MAIN_3: "sha256:new2", "latest": "sha256:new2", SHA_C: "sha256:new2",
            SHA_A: "sha256:handoff", SHA_B: "sha256:abandoned"},
            "scratch": {"some-tag": "sha256:scratch"}})
        self.pushed("movies-worker", SHA_A, 10)
        self.pushed("movies-worker", SHA_B, 60 * 48)
        self.pushed("movies-worker", SHA_C, 60 * 48)
        self.done = self.prune()
        self.left = self.tags("movies-worker")

    def test_the_prune_runs_clean_and_says_what_it_kept_and_deleted(self):
        self.assertEqual(0, self.done.code, self.done.output)
        self.assertEqual("", self.done.stderr)
        self.assertEqual(["movies-worker: kept 3 image(s), deleted 2", "scratch: no main-* tags, left alone"],
                         sorted(self.said(self.done.stdout).splitlines()))

    def test_a_commit_sha_image_pushed_minutes_ago_not_yet_retagged_is_kept(self):
        # Main #2257: ci pushed <sha> at 03:49, the prune ran at 04:00 and deleted it, and publish's re-tag at 04:01
        # found nothing: a commit-sha tag pushed within the window is the hand-off to publish, never a prune's to take
        self.assertIn(SHA_A, self.left)

    def test_one_pushed_long_ago_and_never_published_is_deleted(self):
        self.assertNotIn(SHA_B, self.left)

    def test_the_newest_keep_main_tags_are_kept_and_an_older_one_is_deleted(self):
        self.assertEqual([MAIN_3, MAIN_2], [t for t in (MAIN_3, MAIN_2) if t in self.left])
        self.assertNotIn(MAIN_1, self.left)

    def test_latest_and_an_old_sha_tag_on_a_kept_digest_are_kept(self):
        self.assertIn("latest", self.left)
        self.assertIn(SHA_C, self.left)

    def test_a_repository_with_no_main_tag_is_left_alone(self):
        self.assertEqual(["some-tag"], self.tags("scratch"))


class FailClosedTest(RegistryPruneCase):
    def test_a_failed_keeper_digest_deletes_nothing_from_that_repository_and_fails_the_run(self):
        self.state({"flaky": {MAIN_1: "sha256:oldf", MAIN_3: "sha256:newf", "latest": "sha256:newf"},
                    "other": {MAIN_1: "sha256:oldo", MAIN_3: "sha256:newo"}})
        self.write("state.json.fail-once", MAIN_3)
        done = self.prune(keep=1)
        self.assertEqual(1, done.code, done.output)
        self.assertEqual(["latest", MAIN_1, MAIN_3], self.tags("flaky"))
        self.assertIn("flaky: could not read every keeper's digest, skipped (nothing deleted)\n", done.stderr)
        self.assertEqual([MAIN_3], self.tags("other"), "another repository is still pruned")
        self.assertEqual("other: kept 1 image(s), deleted 1", self.said(done.stdout).strip())


class ShapeTest(RegistryPruneCase):
    def test_an_empty_registry_is_a_clean_run_with_no_output(self):
        done = self.prune()
        self.assertEqual((0, "", ""), (done.code, done.stdout, done.stderr))

    def test_a_digest_shared_by_several_old_tags_goes_once_and_counts_once(self):
        self.state({"r": {MAIN_1: "sha256:shared", "main-20261105050000-4444444": "sha256:shared", MAIN_3: "sha256:new"}})
        done = self.prune(keep=1)
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("r: kept 1 image(s), deleted 1", self.said(done.stdout).strip())
        self.assertEqual([MAIN_3], self.tags("r"))

    def test_a_tag_that_is_not_a_main_tag_is_never_a_keeper(self):
        self.state({"r": {MAIN_3: "sha256:new", "main-2026-nope": "sha256:odd", "v1": "sha256:v1"}})
        self.assertEqual(0, self.prune(keep=5).code)
        self.assertEqual([MAIN_3], self.tags("r"))


if __name__ == "__main__":
    unittest.main()
