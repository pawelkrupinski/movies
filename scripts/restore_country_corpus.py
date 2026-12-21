#!/usr/bin/env python3
"""Restore the recorded pair a hermetic convergence leg replays into this checkout.

Restore the recorded PAIR a hermetic convergence leg replays -- a country's scrape corpus and the enrichment tree
recorded beside it -- into this checkout, exactly as CI's `.github/actions/convergence-setup` does.

  scripts/restore-country-corpus.sh <pl|de|uk|es|us|all>

Where CI keeps them (none of it is in git, bar two stale July corpora -- see below):
  - `hermetic-<code>.txt` in the rolling `convergence-fixtures` release pins the pair:
    `<recording run id> <recorded at> <tree asset>`.
  - the corpus is the `scrape-fixtures-<code>` ARTIFACT of that `Record scrape fixtures` run (14-day retention):
    `scrapes-<code>.tar.gz`, holding test/resources/fixtures/corpus/{cinema-scrapes-<code>.json.gz,
    prod-coverage-<code>.json, prod-films-<code>.json.gz, cinema-scrapes-<code>-sample.json.gz,
    prod-coverage-<code>-sample.json, prod-films-<code>-sample.json.gz} (prod-films only in recordings since
    2026-10-13).
  - the tree is that release asset (`enrichment-<code>-<run>.tar.zst`, ~40-320 MB), unpacked to
    test/resources/fixtures/enrichment-<code>, with every FILL later legs published over it laid on top
    (`convergence-fill.sh fills`), as `restore-enrichment-tree.sh` does in CI.

It fails loudly -- never falls back to anything -- when no pair is pinned, the pinned corpus has expired, or the tree
is gone: a run over anything else is not the experiment CI ran. Record a fresh pair with
`gh workflow run "Record scrape fixtures" --ref main` (~10 min).

No corpus is checked in (the hard clusters apart): the files are gitignored, restored here as on every CI leg.

Exit: 0 restored, 1 a failure (said on stderr; a failed unpack its own status), 64 usage. FIXTURE_RELEASE_TAG (default
convergence-fixtures) and RESTORE_ROOT (default this checkout) are overridable for the test,
scripts/restore_country_corpus_test.py. The reads are lane-2 CLIs, run as they are: convergence-setup.sh pinned,
scripts/ci/gh-optional.sh, unpack-fixture-archive.sh, convergence-fill.sh fills, restore-enrichment-tree.sh."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass
from typing import Dict, List, Mapping, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

COUNTRIES = ("pl", "de", "uk", "es", "us")  # the shell tool's `all` order
RECORD = 'Record one: gh workflow run "Record scrape fixtures" --ref main'
FIXTURES = "test/resources/fixtures"


class Failed(Exception):
    """The restore failed: the message (said as `restore-country-corpus: <message>`) and the exit status."""

    def __init__(self, message: str, code: int = 1) -> None:
        super().__init__(message)
        self.code = code


def noting(lead: str, text: str, tail: str = "") -> str:
    """` lead text tail` when there is a `text`, else nothing."""
    return f"{lead} {text}{tail}" if text else ""


def required(done: bool, message: str, code: int = 1) -> None:
    """Failed(`message`) unless the step `done`."""
    if not done:
        raise Failed(message, code)


@dataclass(frozen=True)
class Pair:
    corpus: str
    recorded: str
    tree: str


def pinned_pair(done: tool_process.Captured, code: str, tag: str) -> Pair:
    """The pair `convergence-setup.sh pinned` printed (corpus run, tree asset, fill asset: trailing ones may be missing);
    Failed when it said the pin is malformed, could not be read, or holds none."""
    marker = f"hermetic-{code}.txt"
    if done.code == 2:
        raise Failed(f"{marker} is malformed")
    if done.code != 0:
        raise Failed(f"could not read release {tag} for {marker} (gh auth?)")
    words = done.stdout.split()
    if not words:
        raise Failed(f"no recorded pair pinned for {code} ({marker} in release {tag}). {RECORD}")
    words += [""] * (3 - len(words))
    return Pair(words[0], words[1], words[2])


class Restorer:
    """One country's pair into `root`, each read one of the CLIs CI's convergence-setup runs."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], repo: str, root: str, files: Files) -> None:
        self.runner, self.env, self.repo, self.root, self.files = runner, dict(env), repo, root, files
        self.tag = self.env["FIXTURE_RELEASE_TAG"]

    def capture(self, argv: List[str], cwd: Optional[str] = None) -> tool_process.Captured:
        """`$(cmd)`: its stdout captured, trailing newlines dropped; its stderr passed on."""
        done = tool_process.capture_loudly(self.runner, tool_process.Command(argv, self.env, cwd=cwd))
        return tool_process.Captured(done.code, done.stdout.rstrip("\n"), done.stderr)

    def script(self, relative: str) -> str:
        return os.path.join(self.repo, relative)

    def restore(self, code: str) -> None:
        with self.files.scratch() as work:
            pair = self.pinned(code)
            print(f"==> {code}: corpus from recording run {pair.corpus} ({pair.recorded}), tree {pair.tree}",
                  flush=True)
            self.lay_corpus(code, pair, work)
            self.lay_tree(code, pair, os.path.join(work, "tree"))

    def pinned(self, code: str) -> Pair:
        """The pin's one reader, shared with CI's convergence-setup."""
        done = self.capture([self.script(".github/scripts/convergence-setup.sh"), "pinned", code])
        return pinned_pair(done, code, self.tag)

    def lay_corpus(self, code: str, pair: Pair, work: str) -> None:
        artifact = f"scrape-fixtures-{code}"
        done = self.capture([self.script("scripts/ci/gh-optional.sh"), "run", "download", pair.corpus, "--name",
                             artifact, "--dir", os.path.join(work, "corpus")])
        required(done.code == 0, f"could not download {artifact} from run {pair.corpus}")
        archive = os.path.join(work, "corpus", f"scrapes-{code}.tar.gz")
        required(done.stdout == "present" and self.files.is_file(archive),
                 f"recording run {pair.corpus}'s {artifact} artifact is gone (14-day retention). {RECORD}")
        status = self.runner.run(tool_process.Command(
            [self.script(".github/scripts/unpack-fixture-archive.sh"), archive, self.root], self.env))
        required(status == 0, "", status)
        scrapes = f"{FIXTURES}/corpus/cinema-scrapes-{code}.json.gz"
        required(self.files.is_file(os.path.join(self.root, scrapes)), f"{archive} held no {scrapes}")
        size = self.capture(["du", "-h", os.path.join(self.root, scrapes)]).stdout.split("\t")[0]
        print(f"    corpus: {size} {scrapes}", flush=True)

    def lay_tree(self, code: str, pair: Pair, stage: str) -> None:
        done = self.capture([self.script(".github/scripts/convergence-fill.sh"), "fills", code, pair.corpus],
                            cwd=self.repo)
        required(done.code == 0, f"could not list the fills published over {pair.tree}")
        fills = done.stdout
        status = self.runner.run(tool_process.Command(
            [self.script(".github/scripts/restore-enrichment-tree.sh"), code, "hermetic", stage],
            {**self.env, "KINOWO_CONVERGENCE_TREE_ASSET": pair.tree, "KINOWO_CONVERGENCE_FILL_ASSETS": fills},
            cwd=self.repo))
        required(status == 0, f"could not restore the pinned tree {pair.tree}" + noting(" and its fills", fills))
        tree = f"{FIXTURES}/enrichment-{code}"
        required(self.files.is_dir(os.path.join(stage, tree)), f"{pair.tree} held no enrichment-{code} tree")
        replace_tree(self.files, os.path.join(stage, FIXTURES), os.path.join(self.root, FIXTURES), f"enrichment-{code}")
        count = count_files(self.files, os.path.join(self.root, tree))
        print(f"    tree:   {count} files in {tree}" + noting(" (fills:", fills, ")"), flush=True)


def replace_tree(files: Files, staged: str, fixtures: str, tree: str) -> None:
    """The tree REPLACES the local one, never merges into it: what a local run fetched live is not in the pair, and a
    hermetic replay must not find it. Every other staged entry is copied over what is there (`cp -a`)."""
    files.remove_tree(os.path.join(fixtures, tree))
    files.make_directories(fixtures)
    for entry in files.list(staged):
        source, target = os.path.join(staged, entry), os.path.join(fixtures, entry)
        if files.is_dir(source) and not files.is_link(source):
            files.copy_tree(source, target)
        else:
            files.copy_entry(source, target)


def count_files(files: Files, directory: str) -> int:
    """`find DIR -type f | wc -l`: regular files, a symbolic link not one."""
    return sum(1 for path in files.under(directory) if files.is_file(path) and not files.is_link(path))


def main(argv: List[str], env: Dict[str, str]) -> int:
    which = argv[0] if argv else ""
    if which not in COUNTRIES + ("all",):
        print(f"usage: {sys.argv[0]} <pl|de|uk|es|us|all>", file=sys.stderr)
        return 64
    repo = os.path.dirname(HERE)
    env = {**env, "FIXTURE_RELEASE_TAG": env.get("FIXTURE_RELEASE_TAG") or "convergence-fixtures"}
    restorer = Restorer(tool_process.SubprocessRunner(), env, repo, env.get("RESTORE_ROOT") or repo, Files.here())
    try:
        for code in COUNTRIES if which == "all" else (which,):
            restorer.restore(code)
    except Failed as failed:
        if str(failed):
            print(f"restore-country-corpus: {failed}", file=sys.stderr)
        return failed.code
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment())))
