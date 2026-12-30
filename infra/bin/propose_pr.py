#!/usr/bin/env python3
"""Turn a bot's patch into ONE pull request on a fixed branch, opened or updated in place.

  PROPOSE_TOKEN=... infra/bin/propose-pr [-C <checkout>] [--repo <owner/name>] --branch <branch> <out dir>
  PROPOSE_TOKEN=... infra/bin/propose-pr [-C <checkout>] [--repo <owner/name>] --branch-prefix <prefix> <dir>

<out dir> holds changes.patch, title and body.md; <checkout> (default: here) is a clean checkout of
<repo>'s main (default $GITHUB_REPOSITORY). Needs git. Two callers, both in
.github/workflows/nix-update.yml: infra/bin/nix-update's output as branch nix-update/all here, and
infra/bin/image_pins.py --gitops-out's as branch image-pins/all in pawelkrupinski/movies-gitops.
With --branch-prefix every subdirectory <dir>/<name>/ is one such out dir, proposed as branch <prefix><name>:
each newer major's own PR (nix-update/major-<name>, image-pins/major-<name>). Every branch is one commit on the
checkout's starting commit (main), never on the branch proposed before it.

WITH THE SYNC BOT APP'S TOKEN, NOT THE JOB'S: github.com fires no `pull_request` workflows for a PR the
job's GITHUB_TOKEN opens, so the checks a reviewer needs would never run. nix-update.yml mints it
(actions/create-github-app-token) for every repository it proposes to.

THE BRANCH IS REBUILT FROM main EVERY WEEK AND FORCE-PUSHED, so an open PR always shows this
week's change against today's main -- UNLESS someone else has pushed to it (to drop an upgrade,
fix a host). Then it is left alone and the run says so: a weekly job silently discarding a
person's commits is the one thing this must never do.

THE TOKEN NEVER GOES ON ARGV: the REST API takes it in a request header, git in its GIT_CONFIG_* environment.
Tests: infra/bin/propose_pr_test.py (a fake forge on 127.0.0.1; never GitHub)."""
from __future__ import annotations

import base64
import json
import os
import sys
from dataclasses import dataclass
from typing import Dict, List, Mapping, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from processes import machine  # noqa: E402
from seams import tool_files, tool_http  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

USAGE = ("usage: propose-pr [-C <checkout>] [--repo <owner/name>] (--branch <branch> | --branch-prefix <prefix>) "
         "<out dir>")
BOT_EMAIL = "ci-bot@kinowo.invalid"
TIMEOUT = 60.0
JSON = {"Content-Type": "application/json"}


@dataclass(frozen=True)
class Call:
    checkout: str
    repo: str
    branch: str
    out: str


class Refused(Exception):
    """A command line or an environment the tool cannot run on: the line said on stderr, and the exit."""

    def __init__(self, line: str, code: int) -> None:
        super().__init__(line)
        self.code = code


def read_flags(argv: Sequence[str]) -> Tuple[Dict[str, str], List[str]]:
    """The `-C` / `--repo` / `--branch` pairs, and the words left (the last of them the out dir)."""
    flags: Dict[str, str] = {}
    rest = list(argv)
    while len(rest) > 1:
        if rest[0] not in ("-C", "--repo", "--branch", "--branch-prefix"):
            raise Refused(USAGE, 2)
        flags[rest[0]] = rest[1]
        rest = rest[2:]
    return flags, rest


def parse(argv: Sequence[str], env: Mapping[str, str]) -> Call:
    """The call; with --branch-prefix its `branch` is the prefix and `out` the directory of proposals."""
    flags, rest = read_flags(argv)
    repo = flags.get("--repo", env.get("GITHUB_REPOSITORY", ""))
    branch = flags.get("--branch", "") or flags.get("--branch-prefix", "")
    if not rest or not branch or ("--branch" in flags and "--branch-prefix" in flags):
        raise Refused(USAGE, 1)
    if not repo:
        raise Refused(USAGE + " (or $GITHUB_REPOSITORY)", 1)
    for name, why in (("PROPOSE_TOKEN", " (the Sync Bot App token nix-update.yml mints)"), ("GITHUB_SERVER_URL", "")):
        if not env.get(name):
            raise Refused(f"{name} is not set{why}", 1)
    return Call(flags.get("-C", "."), repo, branch, os.path.abspath(rest[0]))


def basic_header(token: str) -> str:
    """github.com's git endpoint takes basic auth (x-access-token:<token>, as actions/checkout sends), not a `token`
    header; the REST API takes `Authorization: token`."""
    return "Authorization: basic " + base64.b64encode(f"x-access-token:{token}".encode()).decode()


class Forge:
    """The forge: its git (the token in the environment only) and its pulls API (the token in a header)."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], http: tool_http.Http, call: Call) -> None:
        token = env["PROPOSE_TOKEN"]
        authed = {**env, "GIT_CONFIG_COUNT": "1", "GIT_CONFIG_KEY_0": "http.extraHeader",
                  "GIT_CONFIG_VALUE_0": basic_header(token)}
        self.authed, self.plain = tool_git.Git(runner, authed, call.checkout), tool_git.Git(runner, env, call.checkout)
        self.http, self.headers, self.call = http, {"Authorization": f"token {token}"}, call
        self.remote = f"{env['GITHUB_SERVER_URL']}/{call.repo}.git"
        self.api = f"{env.get('GITHUB_API_URL') or 'https://api.github.com'}/repos/{call.repo}"

    def others_commits(self) -> str:
        """The commits on the branch by anyone but the bot, '' when there are none or no branch yet. A failed read
        raises: it must stop the run, not read as 'nothing to protect'."""
        branch = self.call.branch
        if not self.authed.text("ls-remote", "--heads", self.remote, f"refs/heads/{branch}").strip():
            return ""
        if (self.plain.line("rev-parse", "--is-shallow-repository") or "") == "true":
            # a shallow checkout would read main's own older commits as the branch's: deepen it first
            self.authed.text("fetch", "-q", "--unshallow", self.remote, "main")
        self.authed.text("fetch", "-q", self.remote, f"+refs/heads/{branch}:refs/remotes/propose-pr/existing")
        log = self.plain.text("log", "--format=%ae %h %s", "HEAD..propose-pr/existing")
        return "\n".join(line for line in log.splitlines() if not line.startswith(f"{BOT_EMAIL} "))

    def commit_and_push(self, patch: str, message: str) -> str:
        """The patch as one commit on the checkout's commit, pushed; the checkout left back on that commit (detached),
        so the next proposal from it starts from main too, whether this one pushed or failed."""
        start = (self.plain.line("rev-parse", "HEAD") or "").strip()
        try:
            self.plain.text("checkout", "-q", "-B", self.call.branch)
            self.plain.text("apply", "--index", patch)
            committed = self.plain.call("-c", "user.name=ci-bot", "-c", f"user.email={BOT_EMAIL}", "commit", "-q", "-F",
                                        "-", input=message, quiet=True)
            succeeded(committed, "commit")
            self.authed.text("push", "-q", "--force", self.remote, f"HEAD:refs/heads/{self.call.branch}")
            return (self.plain.line("rev-parse", "--short", "HEAD") or "").strip()
        finally:
            self.plain.call("reset", "-q", "--hard", quiet=True)
            self.plain.call("checkout", "-q", "--detach", start, quiet=True)

    def open_pull(self, title: str, body: str) -> Tuple[str, int]:
        """Open the PR, or update the open one in place: ('opened' or 'updated', its number)."""
        owner, branch = self.call.repo.split("/", 1)[0], self.call.branch
        listed = self.require(self.http.get(f"{self.api}/pulls?state=open&head={owner}:{branch}", TIMEOUT,
                                            headers=self.headers))
        found = [p["number"] for p in listed.json() if p.get("head", {}).get("ref") == branch]
        payload = {"title": title, "body": body}
        if found:
            data = json.dumps(payload).encode()
            self.require(self.http.send("PATCH", f"{self.api}/pulls/{found[0]}", TIMEOUT, {**self.headers, **JSON}, data, True))
            return "updated", int(found[0])
        made = self.require(self.http.post(f"{self.api}/pulls", TIMEOUT, headers=self.headers,
                                           json_body={**payload, "head": branch, "base": "main"}))
        return "opened", int(made.json()["number"])

    @staticmethod
    def require(answer: tool_http.Response) -> tool_http.Response:
        """curl -f: an error status ends the run (exit 22)."""
        if not answer.ok:
            raise Refused(f"curl: (22) The requested URL returned error: {answer.status}", 22)
        return answer


def succeeded(done: tool_process.Captured, what: str) -> None:
    """A git that failed is the run's failure: `git <what>: its stderr`, its exit status."""
    if done.code != 0:
        raise tool_git.Failed(done.code, ["git", what], done.stdout, done.stderr)


class Summary:
    """`echo line | tee -a $GITHUB_STEP_SUMMARY`: a line said and kept for the job's summary."""

    def __init__(self, files: tool_files.Files, path: str) -> None:
        self.files, self.path = files, path

    def say(self, *lines: str) -> None:
        for line in lines:
            print(line)
            self.files.append_text(self.path, line + "\n")


def leave_alone(call: Call, others: str, summary: Summary) -> None:
    summary.say(f"**{call.branch} has commits by someone other than ci-bot, so this week's run left it alone:**",
                "```", others, "```", "Merge or close its PR (or delete the branch) and the next run proposes afresh.")


def clean_start(forge: Forge, env: Mapping[str, str]) -> int:
    """The bot upgraded THIS checkout in place and the patch is its record: start from a clean main, so the branch is
    exactly the patch. Never anywhere but a CI job, where the checkout is the job's own."""
    if forge.plain.ok("diff", "--quiet", "HEAD"):
        return 0
    if env.get("GITHUB_ACTIONS") != "true":
        print("the checkout has uncommitted changes; outside CI this will not discard them", file=sys.stderr)
        return 1
    forge.plain.text("reset", "-q", "--hard", "HEAD")
    return 0


def propose(call: Call, env: Mapping[str, str], forge: Forge, files: tool_files.Files) -> int:
    summary = Summary(files, env.get("GITHUB_STEP_SUMMARY") or os.devnull)
    patch = os.path.join(call.out, "changes.patch")
    if not files.exists(patch) or files.size(patch) == 0:
        print("nothing to propose")
        return 0
    others = forge.others_commits()
    if others:
        leave_alone(call, others, summary)
        return 0
    if (code := clean_start(forge, env)) != 0:
        return code
    title = files.read_text(os.path.join(call.out, "title")).rstrip("\n")
    run = f"{env.get('GITHUB_REPOSITORY', '?')}, run {env.get('GITHUB_RUN_ID', '?')}"
    sha = forge.commit_and_push(patch, f"{title}\n\nWeekly .github/workflows/nix-update.yml in {run}.\n")
    print(f"pushed {call.branch} ({sha})")
    first = title.split("\n", 1)[0]
    verb, number = forge.open_pull(first, files.read_text(os.path.join(call.out, "body.md")))
    summary.say(f"{verb} PR #{number}: {first}", f"{env['GITHUB_SERVER_URL']}/{call.repo}/pull/{number}")
    return 0


def proposals(call: Call, files: tool_files.Files) -> List[Call]:
    """--branch-prefix's calls: one per subdirectory of its out dir, the prefix and the name its branch (none when the
    directory is missing: no newer major this week)."""
    names = [n for n in files.list(call.out) if files.is_dir(os.path.join(call.out, n))] if files.is_dir(call.out) else []
    return [Call(call.checkout, call.repo, call.branch + n, os.path.join(call.out, n)) for n in names]


def propose_all(calls: List[Call], env: Mapping[str, str], runner: tool_process.Runner, http: tool_http.Http,
                files: tool_files.Files) -> int:
    """Each proposal in turn, one failing never stopping the rest: the worst exit."""
    if not calls:
        print("nothing to propose")
        return 0
    worst = 0
    for call in calls:
        try:
            code = propose(call, env, Forge(runner, env, http, call), files)
        except Refused as refused:
            print(f"{call.branch}: {refused}", file=sys.stderr)
            code = refused.code
        except tool_git.Failed as failed:
            print(f"{call.branch}: {failed}", file=sys.stderr)
            code = failed.returncode or 1
        worst = worst or code
    return worst


def main(argv: Sequence[str], env: Mapping[str, str], runner: tool_process.Runner, http: tool_http.Http,
         files: tool_files.Files) -> int:
    try:
        call = parse(argv, env)
        if "--branch-prefix" in argv:
            return propose_all(proposals(call, files), env, runner, http, files)
        return propose(call, env, Forge(runner, env, http, call), files)
    except Refused as refused:
        print(refused, file=sys.stderr)
        return refused.code
    except tool_git.Failed as failed:
        print(failed, file=sys.stderr)
        return failed.returncode or 1


if __name__ == "__main__":
    environment = machine.environment()
    sys.exit(main(sys.argv[1:], environment, tool_git.shared_runner(), tool_http.Http.here(), tool_files.Files.here()))
