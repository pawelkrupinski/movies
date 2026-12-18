"""WHAT CONVERGENCE_REUSE READS OF THE REPOSITORY AND THE FORGE (split out of convergence_reuse.py): the tree key of a
commit, the runs, jobs, facts and statuses `gh` answers, and the pair a hermetic leg would resolve now. Every read that
cannot be made is `Unproven`: no reuse, said why. The judgement (convergence_judge.py) and the matrix (convergence_rows.py)
read nothing themselves."""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
from typing import Any, Dict, List, NamedTuple, Optional, Protocol, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, os.path.join(HERE, os.pardir, "lib"))
import ci_machine  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from vcs import tool_github  # noqa: E402
PATHS_FILE = ".github/convergence-paths.txt"
WORKFLOW = ".github/workflows/identity-model-convergence.yml"
WORKFLOW_FILE = "identity-model-convergence.yml"
# TWO SUITES, TWO WORKFLOWS (the owner, 2026-11-08): `Identity takes` runs every leg's takes rows (takes, takes-base, the
# takes-drift rows, the harnesses' A/A rows), `Identity model convergence` the rest (convergence, the order passes and their
# comparisons, next-day). Both gate. The countries' rows (LEG_ROWS) are written once, in the convergence workflow, and the
# takes preflight reads them there. Convergence's preflight dispatches the takes run of every run it makes, titled
# TAKES_TITLE: a takes run's parent is the convergence run it was dispatched for (takes_child).
TAKES_WORKFLOW = ".github/workflows/identity-takes.yml"
TAKES_WORKFLOW_FILE = "identity-takes.yml"
SEED_KEYS = ("drift-seed-1", "drift-seed-2")
SUITES = ("convergence", "takes")
SUITE_FILES = {"convergence": WORKFLOW_FILE, "takes": TAKES_WORKFLOW_FILE}
TAKES_TITLE = "Identity takes (convergence run {})"
FACTS_ARTIFACT = "convergence-reuse-facts"
FACTS_NAME = "facts.json"
GH_SECONDS = 60
STATUS_PAGES = 4
BASE_WALK = 100

Status = Dict[str, Any]
StatusCache = Dict[str, List[Status]]


class Unproven(Exception):
    """A fact this run could not read: no reuse, said why."""


class FactsDownload(NamedTuple):
    """What `gh run download` of a run's facts artifact answered, and the facts file's text where it left one."""
    reply: tool_process.Captured
    text: Optional[str]


class Reads(Protocol):
    """What the reads ask of the checkout, the environment and `gh`: `LiveReads` answers from them, a unit test's from
    a table. Every method one read; the decisions (what is Unproven, how far to page, which base) are this module's."""

    def call(self, args: Sequence[str]) -> tool_process.Captured: ...

    def repo_name(self) -> str: ...

    def show(self, rev: str, path: str) -> str: ...

    def ls_tree(self, rev: str) -> str: ...

    def rev_parse(self, rev: str) -> Optional[str]: ...

    def first_parents(self, sha: str, count: int) -> List[str]: ...

    def facts_download(self, run_id: str) -> FactsDownload: ...

    def pin(self, code: str) -> str: ...

    def fills(self, code: str, corpus: str) -> List[str]: ...


class LiveReads:
    """The checkout at `root`, the environment and `gh` (the leaf: each method one read, no decision beyond "it could not be read")."""

    def __init__(self, root: str) -> None:
        self.root = root

    def call(self, args: Sequence[str]) -> tool_process.Captured:
        return tool_github.GitHub.here(Files.here()).call(args, GH_SECONDS, quiet=True)

    def repo_name(self) -> str:
        env = ci_machine.environment()
        return env.get("GH_REPO") or env.get("GITHUB_REPOSITORY", "")

    def show(self, rev: str, path: str) -> str:
        return tool_git.Git.here(self.root).text("show", f"{rev}:{path}")

    def ls_tree(self, rev: str) -> str:
        return tool_git.Git.here(self.root).text("ls-tree", "-r", "--full-tree", rev)

    def rev_parse(self, rev: str) -> Optional[str]:
        try:
            return tool_git.Git.here(self.root).text("rev-parse", "--verify", f"{rev}^{{commit}}").strip()
        except subprocess.CalledProcessError:
            return None

    def first_parents(self, sha: str, count: int) -> List[str]:
        return tool_git.Git.here(self.root).text("rev-list", "--first-parent", f"--max-count={count}", f"{sha}^").split()

    def facts_download(self, run_id: str) -> FactsDownload:
        with ci_machine.scratch() as tmp:
            reply = self.call(["run", "download", str(run_id), "-n", FACTS_ARTIFACT, "-D", tmp])
            return FactsDownload(reply, self.facts_text(os.path.join(tmp, FACTS_NAME)))

    def facts_text(self, path: str) -> Optional[str]:
        return ci_machine.read_text(path) if ci_machine.is_file(path) else None

    def pin(self, code: str) -> str:
        setup = os.path.join(ROOT, ".github/scripts/convergence-setup.sh")
        return ci_machine.run(["bash", setup, "pinned", code], capture_output=True, check=True, timeout=GH_SECONDS).stdout.strip()

    def fills(self, code: str, corpus: str) -> List[str]:
        fill = os.path.join(ROOT, ".github/scripts/convergence-fill.sh")
        return ci_machine.run(["bash", fill, "fills", code, corpus], capture_output=True, check=True,
                              timeout=GH_SECONDS).stdout.split()


LIVE: Reads = LiveReads(ROOT)  # what each read uses unless handed another


# ── the key ───────────────────────────────────────────────────────────────────────────────────────────────────────────


def patterns_of(text: str) -> List[str]:
    """The paths file's patterns, as the changed-paths action's matches.sh reads them: `dir/**`, an exact path, either
    `!`-prefixed to take paths out; `#` comments, blanks, a YAML list's `- ` and quotes dropped."""
    out: List[str] = []
    for line in text.splitlines():
        line = line.strip()
        line = re.sub(r"^-\s*", "", line).strip("'\"")
        if line and not line.startswith("#"):
            out.append(line)
    return out


def under(path: str, pattern: str) -> bool:
    return path.startswith(pattern[:-2]) if pattern.endswith("/**") else path == pattern


def listed(path: str, patterns: List[str]) -> bool:
    included = any(under(path, p) for p in patterns if not p.startswith("!"))
    return included and not any(under(path, p[1:]) for p in patterns if p.startswith("!"))


def key(rev: str = "HEAD", reads: Reads = LIVE) -> str:
    """sha256 over `<mode> <type> <object>\\t<path>` of every path the commit's own paths file lists, in path order: two
    commits share a key exactly when every such file is byte-identical (and the file itself is listed)."""
    patterns = patterns_of(reads.show(rev, PATHS_FILE))
    return tree_digest(rev, patterns, reads.ls_tree(rev))


def tree_digest(rev: str, patterns: List[str], listing: str) -> str:
    """The key of a commit whose paths file holds `patterns`, over its `ls-tree -r` listing (Unproven when no pattern)."""
    if not patterns:
        raise Unproven(f"{rev} lists no convergence paths")
    digest = hashlib.sha256()
    for line in listing.splitlines():
        meta, path = line.split("\t", 1)
        if listed(path, patterns):
            digest.update(f"{meta}\t{path}\n".encode())
    return digest.hexdigest()


def same_tree(a: Optional[str], b: Optional[str], reads: Reads = LIVE) -> bool:
    if not a or not b:
        return False
    first, second = reads.rev_parse(a), reads.rev_parse(b)
    if first is None or second is None:
        return False
    return first == second or key(first, reads) == key(second, reads)


def workflow_at(rev: str, reads: Reads = LIVE) -> str:
    return reads.show(rev, WORKFLOW)


# ── reading the forge ─────────────────────────────────────────────────────────────────────────────────────────────────


def gh(*args: str, parse: bool = True, reads: Reads = LIVE) -> Any:
    res = reads.call(args)
    if res.code != 0:
        raise Unproven(f"gh {' '.join(args[:3])}: {res.stderr.strip()[:200] or 'exit ' + str(res.code)}")
    if not parse:
        return res.stdout
    try:
        return json.loads(res.stdout)
    except ValueError:
        raise Unproven(f"gh {' '.join(args[:3])}: no JSON in its answer")


def repo(reads: Reads = LIVE) -> str:
    name = reads.repo_name()
    if not name:
        raise Unproven("no GH_REPO")
    return name


def run_json(run_id: str, reads: Reads = LIVE) -> Status:
    return gh("api", f"repos/{repo(reads)}/actions/runs/{run_id}", reads=reads)


def run_jobs(run_id: str, reads: Reads = LIVE) -> List[Status]:
    answer: Dict[str, Any] = gh("api", f"repos/{repo(reads)}/actions/runs/{run_id}/jobs?per_page=100", reads=reads) or {}
    return answer.get("jobs") or []


def run_facts(run_id: str, reads: Reads = LIVE) -> Optional[Dict[str, Any]]:
    """The run's facts artifact, or None when it has none (a run from before them); a failed read is Unproven."""
    download = reads.facts_download(run_id)
    res = download.reply
    if res.code != 0:
        if "no artifact" in (res.stderr + res.stdout).lower():
            return None
        raise Unproven(f"gh run download {run_id}: {res.stderr.strip()[:200]}")
    return json.loads(download.text) if download.text is not None else None


def statuses(sha: str, cache: StatusCache, reads: Reads = LIVE) -> List[Status]:
    """Every status on `sha`, newest id first."""
    if sha not in cache:
        out: List[Status] = []
        for page in range(1, STATUS_PAGES + 1):
            batch = gh("api", f"repos/{repo(reads)}/commits/{sha}/statuses?limit=50&page={page}", reads=reads)
            out += batch or []
            if not batch or len(batch) < 50:
                break
        cache[sha] = sorted(out, key=lambda s: s.get("id", 0), reverse=True)
    return cache[sha]


def state(status: Status) -> str:
    return status.get("status") or status.get("state") or ""


def takes_context(code: str) -> str:
    return f"identity takes ({code})"


def _run_marks(run: Status) -> Tuple[str, str]:
    return (f"/actions/runs/{run.get('id')}", f"/actions/runs/{run.get('run_number')}")


def source_base(code: str, sha: str, run: Status, cache: StatusCache, reads: Reads = LIVE) -> Optional[str]:
    """The base the source's takes check judged `sha` against: its `identity takes (<code>)` status of that run."""
    marks = _run_marks(run)
    for s in statuses(sha, cache, reads):
        if s.get("context") == takes_context(code) and str(s.get("target_url", "")).endswith(marks):
            m = re.search(r"\bbase ([0-9a-f]{7,40}) vs head", s.get("description", ""))
            return m.group(1) if (m and state(s) == "success") else None
    return None


def main_base(code: str, sha: str, cache: StatusCache, reads: Reads = LIVE) -> Optional[str]:
    """The base main's takes check would take for `sha`: the newest commit before it, first parents, whose newest
    `identity takes (<code>)` status passed (identity-takes-check.sh's pick_base)."""
    for commit in reads.first_parents(sha, BASE_WALK):
        for s in statuses(commit, cache, reads):
            if s.get("context") == takes_context(code):
                if state(s) == "success":
                    return commit
                break
    return None


def pair_of(code: str, reads: Reads = LIVE) -> str:
    """One country's pair: the pin's line, then the fills published over its tree, sorted."""
    try:
        pin = reads.pin(code)
        corpus = pin.split()[0] if pin else ""
        fills = reads.fills(code, corpus) if corpus else []
    except (OSError, subprocess.SubprocessError) as e:
        raise Unproven(f"could not read {code}'s pair: {e}")
    if not pin:
        raise Unproven(f"no pair pinned for {code}")
    return " ".join([pin] + sorted(fills))


def takes_child(run_id: str, reads: Reads = LIVE) -> Optional[str]:
    """The Identity takes run convergence's run `run_id` dispatched (its title, TAKES_TITLE), or None when none is listed."""
    title = TAKES_TITLE.format(run_id)
    for page in range(1, STATUS_PAGES + 1):
        answer: Dict[str, Any] = gh("api", f"repos/{repo(reads)}/actions/workflows/{TAKES_WORKFLOW_FILE}/runs?per_page=100&page={page}", reads=reads) or {}
        runs: List[Status] = answer.get("workflow_runs") or []
        for run in runs:
            if run.get("display_title") == title:
                return str(run["id"])
        if len(runs) < 100:
            break
    return None


def copy_statuses(run: Status, sha: str, reads: Reads = LIVE) -> None:
    """The source's statuses of its run, onto `sha` when it is another commit: the next takes check's pick_base and the
    next reuse read them there."""
    cache: StatusCache = {}
    marks = _run_marks(run)
    latest: Dict[str, Status] = {}
    for s in statuses(run["head_sha"], cache, reads):
        if str(s.get("target_url", "")).endswith(marks) and s.get("context") not in latest:
            latest[s["context"]] = s
    for context, s in sorted(latest.items()):
        gh("api", "-X", "POST", f"repos/{repo(reads)}/statuses/{sha}", "-f", f"state={state(s)}", "-f", f"context={context}",
           "-f", f"description={('reused: ' + s.get('description', ''))[:140]}", "-f",
           f"target_url={s.get('target_url', '')}", parse=False, reads=reads)
