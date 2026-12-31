#!/usr/bin/env python3
# Purpose: Moves a `deployed-*` marker tag or a rolling release's tag to a commit through the REST API, retrying a 403 or 5xx a bounded number of times
"""Point the lightweight tag ref `refs/tags/deployed-<tier>` at a commit: PATCH the ref, create it when missing; retry a refusal.

  move_deployed_marker.py <repository> <ref> <sha>
  env: MARKER_ATTEMPTS (default 4), MARKER_BACKOFF_SECONDS (default 15; the wait before attempt n+1 is n times it)

main.yml's publish-web / publish-worker record "an image exists for this commit" through it, which the tier gate reads;
publish-rolling-release.sh moves a rolling release's tag (android-latest) through it.

WHY A RETRY. Main #4166 (2026-12-27 11:55Z): both publish jobs' PATCH and POST fallback got `HTTP 403 Resource not
accessible by integration` for a token whose job holds `contents: write`; every run before and after, workflow-file
changes inside the tag's interval or not, moved the same tag. A 403 with nothing changed is GitHub failing the call,
not a policy, so one call chain is tried again after a growing wait -- and each retry says what it lost, never silent.
The LAST failure is the step's failure (exit 1, an ::error::): the tier gate depends on the marker, so a persistent
403 (a real permission loss) still fails the job, after about a minute.

WHY THE HEADERS. Main #4172 (15:03Z) was refused the same way; neither 403 said why. The PATCH runs as `gh api -i`, and
each warning and the error name the refused answer's status, request id (what GitHub support traces), the permissions
GitHub says the endpoint accepts, and the rate-limit state, so the next refusal names its cause. Only a missing ref (404,
or 422 "Reference does not exist") is created by POST: a refused PATCH is not retried as a POST, whose own 403 used to
replace the PATCH's answer in the log.

WHY A MARKER MAY STAY BEHIND. Main #4223 (2026-12-28 23:17Z): those headers named the cause, `X-Accepted-Github-Permissions:
contents=write; contents=write,workflows=write`, refused on all four attempts. In every refused write of 60 Main runs, main's
tip already held a .github/workflows edit the target commit lacked: GitHub then reads the move as changing workflow files,
which needs `workflows=write`, a permission no GITHUB_TOKEN can hold. (It is necessary, not sufficient: four such writes
passed.) So on a 403 the move asks GitHub's compare which workflow files main has that the target lacks, and when there are
any it leaves the marker where it is: a warning naming them, exit 0, no retry. A marker behind is main.yml's documented safe
state, the same as a cancelled run's: the change stays inside the tier gate's interval and the next push covers it. A 403
with no such file is still retried and still fails the step.

Stdlib only: the publish jobs check out .github and scripts/ci, nothing else. Tested by move_deployed_marker_test.py."""
from __future__ import annotations

import re
import sys
from typing import List, Protocol, Tuple

import ci_machine  # noqa: E402

TRANSIENT = re.compile(r"HTTP (403|5\d\d)\b")
MISSING = re.compile(r"HTTP (404|422)\b")
NAMED_HEADERS = ("x-github-request-id", "x-accepted-github-permissions", "x-ratelimit-remaining", "x-ratelimit-resource")


class Github(Protocol):
    """What the move asks of the machine: `gh api`, and waiting."""

    def api(self, args: List[str]) -> Tuple[int, str]: ...

    def sleep(self, seconds: float) -> None: ...


class LiveGithub:
    def api(self, args: List[str]) -> Tuple[int, str]:
        done = ci_machine.run(["gh", "api", *args], stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT)
        return done.returncode, done.stdout or ""

    def sleep(self, seconds: float) -> None:
        ci_machine.sleep(seconds)


def what_github_said(said: str) -> str:
    """The refusal's status and the NAMED_HEADERS of `gh api -i`'s answer, as `name=value` words."""
    status = TRANSIENT.search(said) or MISSING.search(said)
    words = [status.group(0)] if status else []
    for line in said.splitlines():
        name, colon, value = line.partition(":")
        if colon and name.strip().lower() in NAMED_HEADERS:
            words.append(f"{name.strip().lower()}={value.strip()}")
    return " ".join(words)


def workflows_main_has(github: Github, repository: str, sha: str) -> List[str]:
    """The .github/workflows files that differ between `sha` and main's tip; none when the compare cannot be read."""
    status, said = github.api([f"/repos/{repository}/compare/{sha}...main", "--jq",
                               '.files[].filename | select(startswith(".github/workflows/"))'])
    return said.split() if status == 0 else []


def stays_behind(github: Github, repository: str, tag: str, sha: str, said: str) -> bool:
    """A 403 while main is ahead in workflow files: say so, and leave the marker where it is (WHY A MARKER MAY STAY BEHIND)."""
    ahead = workflows_main_has(github, repository, sha) if "HTTP 403" in said else []
    if ahead:
        print(f"::warning::{tag} stays behind {sha[:10]}: main is ahead in {', '.join(ahead)}, and GitHub refuses a "
              f"GITHUB_TOKEN ref move that would read as a workflow change ({what_github_said(said)}); the next "
              f"move covers it")
    return bool(ahead)


def move_once(github: Github, repository: str, tag: str, sha: str) -> Tuple[int, str]:
    """PATCH the tag; create it only when the PATCH found no ref. The verdict of the last call and what each said."""
    patched, said = github.api(["--method", "PATCH", "-i", f"/repos/{repository}/git/refs/tags/{tag}",
                                "-f", f"sha={sha}", "-F", "force=true"])
    if patched == 0 or MISSING.search(said) is None:
        return patched, said
    created, also = github.api(["--method", "POST", f"/repos/{repository}/git/refs",
                                "-f", f"ref=refs/tags/{tag}", "-f", f"sha={sha}"])
    return created, said + also


def main(argv: List[str], github: Github) -> int:
    if len(argv) != 3:
        print("usage: move_deployed_marker.py <repository> <ref> <sha>", file=sys.stderr)
        return 2
    repository, ref, sha = argv
    tag = ref.removeprefix("refs/tags/")
    env = ci_machine.environment()
    attempts = int(env.get("MARKER_ATTEMPTS", "4"))
    backoff = float(env.get("MARKER_BACKOFF_SECONDS", "15"))
    said = ""  # MARKER_ATTEMPTS=0 makes no call: the error then names no answer
    for attempt in range(1, attempts + 1):
        status, said = move_once(github, repository, tag, sha)
        sys.stdout.write(said)
        if status == 0:
            return 0
        if stays_behind(github, repository, tag, sha, said):
            return 0
        refusal = TRANSIENT.search(said)
        if attempt == attempts or refusal is None:
            break
        print(f"::warning::moving {tag} to {sha[:10]} failed (attempt {attempt} of {attempts}, {what_github_said(said)}); "
              f"trying again in {attempt * backoff:.0f} s", flush=True)
        github.sleep(attempt * backoff)
    print(f"::error::could not move {tag} to {sha[:10]} ({what_github_said(said)}): its readers would see an older commit")
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], LiveGithub()))
