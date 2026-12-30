"""The forge side of infra/bin/gitops_self_merge.py, as adapters: the movies-gitops pull request over GitHub's REST API
(the Sync Bot App's token in a header, never on argv) and the revert of a merged commit over git. Decisions are not
here (gitops_rollout.py, the orchestrator); `Forge` and `Reverter` are the ports the orchestrator takes, so its tests
hand it fakes (gitops_self_merge_test.py) and these two are held against a fake forge API on `Http.in_memory` and a
local bare repository (gitops_forge_test.py).

  forge.find_pull(branch)       the open PR whose head is `branch`, or None -- ONLY that branch: a `image-pins/major-*`
                                PR is a different branch and is never looked for, so it can never be merged here
  forge.foreign_commits(pull)   commits on the PR by anyone but ci-bot: a person has touched it, so it is theirs
  forge.check_problems(pull)    why the PR's checks are not all green (failed, still running); none configured is no problem
  forge.manifests(pull)         each changed YAML as (path, text on main, text on the branch)
  forge.merge(pull)             squash-merge it at exactly the head that was judged: the merge commit's sha
  reverter.revert(sha)          `git revert` of that commit on main, pushed: the revert commit's sha"""
from __future__ import annotations

import base64
import json
import os
from dataclasses import dataclass
from typing import Any, Dict, List, Mapping, Protocol, Tuple

import tool_git
import tool_process
from seams.tool_files import Files
from seams.tool_http import Http, HttpFailed, Response

from propose_pr import BOT_EMAIL, basic_header

TIMEOUT = 60.0
PUSH_ATTEMPTS = 3   # main may move (Flux's image automation commits to it) between the revert and its push
GOOD_CONCLUSIONS = ("success", "neutral", "skipped")


class ForgeFailed(Exception):
    """The forge said no, or said nothing: the run cannot judge, so it must not merge."""


@dataclass(frozen=True)
class Pull:
    number: int
    head_sha: str
    base_ref: str


class Forge(Protocol):
    def find_pull(self, branch: str) -> "Pull | None": ...

    def foreign_commits(self, pull: Pull) -> List[str]: ...

    def check_problems(self, pull: Pull) -> List[str]: ...

    def manifests(self, pull: Pull) -> List[Tuple[str, str, str]]: ...

    def merge(self, pull: Pull) -> str: ...


class Reverter(Protocol):
    def revert(self, sha: str) -> str: ...


def file_text(answer: Dict[str, Any]) -> str:
    """The text of a `contents` answer (base64, with newlines in it)."""
    return base64.b64decode(str(answer.get("content", ""))).decode("utf-8", errors="replace")


class GitHubForge:
    def __init__(self, http: Http, api: str, repo: str, token: str) -> None:
        self.http, self.url, self.headers = http, f"{api}/repos/{repo}", {"Authorization": f"token {token}"}
        self.owner = repo.split("/", 1)[0]

    def get(self, path: str) -> Any:
        try:
            answer = self.http.get(f"{self.url}{path}", TIMEOUT, headers=self.headers)
        except HttpFailed as error:
            raise ForgeFailed(str(error)) from None
        return self.decoded(answer, f"GET {path}")

    @staticmethod
    def decoded(answer: Response, what: str) -> Any:
        if not answer.ok:
            raise ForgeFailed(f"{what}: HTTP {answer.status}")
        return answer.json()

    def find_pull(self, branch: str) -> "Pull | None":
        listed = self.get(f"/pulls?state=open&head={self.owner}:{branch}&per_page=50")
        found = [p for p in listed if p.get("head", {}).get("ref") == branch]
        return Pull(int(found[0]["number"]), str(found[0]["head"]["sha"]), str(found[0]["base"]["ref"])) if found else None

    def foreign_commits(self, pull: Pull) -> List[str]:
        commits = self.get(f"/pulls/{pull.number}/commits?per_page=100")
        return [f"{c['sha'][:10]} {c['commit']['author']['email']}" for c in commits
                if c["commit"]["author"]["email"] != BOT_EMAIL]

    def check_problems(self, pull: Pull) -> List[str]:
        status = self.get(f"/commits/{pull.head_sha}/status")
        runs = self.get(f"/commits/{pull.head_sha}/check-runs?per_page=100")["check_runs"]
        problems = [f"status {s['context']}: {s['state']}" for s in status["statuses"] if s["state"] != "success"]
        for run in runs:
            if run["status"] != "completed":
                problems.append(f"check {run['name']}: {run['status']}")
            elif run["conclusion"] not in GOOD_CONCLUSIONS:
                problems.append(f"check {run['name']}: {run['conclusion']}")
        return problems

    def manifests(self, pull: Pull) -> List[Tuple[str, str, str]]:
        changed = self.get(f"/pulls/{pull.number}/files?per_page=100")
        paths = [f["filename"] for f in changed if str(f["filename"]).endswith((".yaml", ".yml"))]
        return [(p, self.text_at(p, pull.base_ref), self.text_at(p, pull.head_sha)) for p in paths]

    def text_at(self, path: str, ref: str) -> str:
        """The file at `ref`, '' where it does not exist there (added, or deleted, by the PR)."""
        try:
            answer = self.http.get(f"{self.url}/contents/{path}?ref={ref}", TIMEOUT, headers=self.headers)
        except HttpFailed as error:
            raise ForgeFailed(str(error)) from None
        return "" if answer.status == 404 else file_text(self.decoded(answer, f"GET {path}@{ref}"))

    def merge(self, pull: Pull) -> str:
        """Squash at the head that was judged (`sha`): a commit pushed since makes GitHub refuse with 409."""
        try:
            answer = self.http.send("PUT", f"{self.url}/pulls/{pull.number}/merge", TIMEOUT,
                                    {**self.headers, "Content-Type": "application/json"},
                                    json.dumps({"merge_method": "squash", "sha": pull.head_sha}).encode(), True)
        except HttpFailed as error:
            raise ForgeFailed(str(error)) from None
        return str(self.decoded(answer, f"merge #{pull.number}")["sha"])


class GitRevert:
    """`git revert` of a squash commit, pushed to main, in a clone of its own (never a checkout somebody else is in)."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: Files, remote: str, token: str) -> None:
        self.runner, self.files, self.remote = runner, files, remote
        self.env = {**env, "GIT_CONFIG_COUNT": "1", "GIT_CONFIG_KEY_0": "http.extraHeader",
                    "GIT_CONFIG_VALUE_0": basic_header(token)} if token else dict(env)

    def revert(self, sha: str) -> str:
        parent = self.files.make_scratch("gitops-revert-")
        try:
            tool_git.Git(self.runner, self.env, parent).text("clone", "--quiet", "--branch", "main", self.remote, "repo")
            return self.push_revert(tool_git.Git(self.runner, self.env, os.path.join(parent, "repo")), sha, PUSH_ATTEMPTS)
        finally:
            self.files.remove_tree(parent)

    @staticmethod
    def push_revert(clone: tool_git.Git, sha: str, attempts: int) -> str:
        """The revert on the newest main, pushed; a push main refused (it moved) is retried on the new main."""
        for _ in range(attempts):
            clone.text("fetch", "--quiet", "origin", "main")
            clone.text("reset", "--quiet", "--hard", "origin/main")
            clone.text("-c", "user.name=ci-bot", "-c", f"user.email={BOT_EMAIL}", "revert", "--no-edit", sha)
            if clone.ok("push", "--quiet", "origin", "HEAD:main", quiet=True):
                return (clone.line("rev-parse", "HEAD") or "").strip()
        raise ForgeFailed(f"the revert of {sha[:10]} was refused {attempts} times: main keeps moving")

