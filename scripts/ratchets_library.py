#!/usr/bin/env python3
"""THE SHARED RATCHETS LIBRARY (github.com/pawelkrupinski/ratchets), VENDORED at a release tag in vendor/ratchets.

  scripts/ratchets-library sync TAG [--library DIR]   replace vendor/ratchets with TAG's trees (`git archive` of a checkout of
                                                      the library: DIR, default $RATCHETS_LIBRARY or ~/projects/ratchets) and
                                                      record the tag, its commit and every file's sha256 in vendor/ratchets/VENDORED.tsv
  scripts/ratchets-library vendorable TAG [--library DIR]   exit 2, naming the paths, when TAG lacks one this checkout vendors (PATHS:
                                                      a release older than the path); `sync` refuses the same way
  scripts/ratchets-library check [--library DIR]      every file still has its recorded digest and nothing else is there (an edit,
                                                      an added or a missing file fails); with a library checkout, the recorded tag
                                                      still names the recorded commit, and a newer `vX.Y.Z` tag is SAID (a bump is a choice)

WHY VENDORED, NOT A SUBMODULE (measured 2026-12-20): this repository is worked in by many agents' worktrees at once (each `git worktree
add` would need `git submodule update --init`, and the pre-push hook, `agentctl land` and ~126 workflow checkout steps, sparse ones included,
would each fail on an empty directory); ci-runner reads agentctl's own tree through `git archive`, which carries no submodule contents; and
`git archive` of this repository is what the Docker and Nix builds read. A vendored tree is in every checkout, and `check` holds it
byte-equal to the release it names. Never edit a file there: fix it in the library, tag, then `sync` the tag (the library's `bin/parity`,
run by .github/workflows/library-parity.yaml, is how a bump is judged).

vendor/ratchets/VENDORED.tsv: `tag<TAB>vX.Y.Z` and `commit<TAB><40 hex>` rows, then `<path><TAB><sha256>` for every file.
Exit 0 holds, 1 a difference, 2 could not read."""
from __future__ import annotations

import hashlib
import io
import os
import re
import sys
import tarfile
from typing import Dict, List, Mapping, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams import tool_files  # noqa: E402

VENDOR = "vendor/ratchets"
TABLE = f"{VENDOR}/VENDORED.tsv"
# What of the library a consumer reads: the Python package, the shared defaults, the sbt export and the Scala measures it compiles,
# the JS/TS quality gate's node package (python3 -m ratchets.js_quality runs its report.js), the pinned pyright package
# (ratchets.pyright_run installs it once per lock), the parity harness and the licence
# (the library keeps no consumer's expected differences since v0.9.0).
PATHS = ("python/ratchets", "defaults", "sbt", "jvm/src/main", "jvm/test-support", "jvm/build.sbt", "node/js-quality", "node/pyright", "bin/parity", "LICENSE")
TAG = re.compile(r"^v\d+\.\d+\.\d+$")
COMMIT = re.compile(r"^[0-9a-f]{40}$")
IGNORED = ("__pycache__",)
# Files the library holds now: a copy of one here is a second implementation that drifts (path -> where the one implementation is).
MOVED: Dict[str, str] = {
    "scripts/ci/baseline_ratchet.py": "ratchets.baseline_ratchet (callers import it and hand it trailers.checkout())",
    "scripts/ci/nosync_measure.py": "ratchets.nosync_measure",
    "scripts/design-rules/shell_measure.py": "ratchets.shell_measure",
    "scripts/lib/rules_table.py": "ratchets.rules_table",
    "scripts/design-rules/workflow_runs.py": "ratchets.workflow_runs",
    "scripts/design-rules/collaborators.py": "ratchets.collaborators",
    "scripts/design-rules/design_lint.py": "ratchets.design_lint",
    "scripts/design-rules/design_measure.py": "ratchets.design_measure",
    "scripts/design-rules/model.py": "ratchets.model",
    "scripts/design-rules/naming.py": "ratchets.naming",
    "scripts/design-rules/optional_booleans.py": "ratchets.optional_booleans",
    "scripts/design-rules/packages.py": "ratchets.packages",
    "scripts/design-rules/python_facts.py": "ratchets.python_facts",
    "scripts/design-rules/mobile_facts.py": "ratchets.mobile_facts",
    "scripts/design-rules/mobile_overloads.py": "ratchets.mobile_overloads",
    "scripts/design-rules/scala_names.py": "ratchets.scala_names",
    "scripts/design-rules/splits.py": "ratchets.splits",
    "scripts/design-rules/thread_locals.py": "ratchets.thread_locals",
    "scripts/design-rules/extractors.py": "ratchets.design_languages (the registry's design-source and design-modules rows)",
    "scripts/ci/mobile_quality_measure.py": "ratchets.file_quality (the registry's quality-language swift and kotlin rows)",
    "scripts/ci/mobile_quality_ratchet.py": "ratchets.file_quality",
    "scripts/ci/mobile_quality_report.py": "ratchets.file_quality (scripts/ci/file_quality_report.py is movies' entry)",
    "scripts/ci/config_quality_measure.py": "ratchets.file_quality (the registry's quality-language nix, terraform and twirl rows)",
    "scripts/ci/config_quality_ratchet.py": "ratchets.file_quality",
    "scripts/ci/config_quality_report.py": "ratchets.file_quality (scripts/ci/file_quality_report.py is movies' entry)",
    "scripts/ci/js_quality_ratchet.py": "ratchets.js_quality (the registry's quality-language js row)",
    "testkit/src/main/scala/tools/ThePoint.scala": "ratchets.testsupport.ThePoint (vendor/ratchets/jvm/test-support, build.sbt's ratchetsTestSupport)",
    "testkit/src/main/scala/tools/Equivalence.scala": "ratchets.testsupport.Equivalence (vendor/ratchets/jvm/test-support, build.sbt's ratchetsTestSupport)",
    "scripts/js-quality/clones.js": "vendor/ratchets/node/js-quality/clones.js",
    "scripts/js-quality/coupling.js": "vendor/ratchets/node/js-quality/coupling.js",
    "scripts/js-quality/facts.js": "vendor/ratchets/node/js-quality/facts.js",
    "scripts/js-quality/functions.js": "vendor/ratchets/node/js-quality/functions.js",
    "scripts/js-quality/report.js": "vendor/ratchets/node/js-quality/report.js",
    "scripts/js-quality/package.json": "vendor/ratchets/node/js-quality/package.json",
    "scripts/js-quality/package-lock.json": "vendor/ratchets/node/js-quality/package-lock.json",
}
HEADER = "# THE SHARED RATCHETS LIBRARY at a release tag, byte for byte (scripts/ratchets-library sync TAG): tag, commit, then every file's sha256.\n"


class Unreadable(ValueError):
    """Something the tool could not read: exit 2, never a verdict."""


def digest_of(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def vendored_files(files: tool_files.Files) -> List[str]:
    """Every file below vendor/ratchets but its table, by path from there, sorted."""
    base = files.path(VENDOR)
    found = [os.path.relpath(p, base) for p in files.under(VENDOR) if not any(part in IGNORED for part in p.split(os.sep))]
    return sorted(p for p in found if p != "VENDORED.tsv")


def table_rows(files: tool_files.Files) -> List[List[str]]:
    """The recorded table's rows as cells (comments and blank lines left out); Unreadable when it cannot be read or a row is off its shape."""
    try:
        text = files.read_text(TABLE)
    except OSError as error:
        raise Unreadable(f"{TABLE} cannot be read: {error}") from error
    rows = [line.split("\t") for line in text.splitlines() if line.strip() and not line.startswith("#")]
    for cells in rows:
        if len(cells) != 2:
            raise Unreadable(f"{TABLE}: not `<key><TAB><value>`: {cells!r}")
    return rows


def read_table(files: tool_files.Files) -> Tuple[Dict[str, str], Dict[str, str]]:
    """({'tag': .., 'commit': ..}, {path: sha256}) of the recorded table."""
    rows = table_rows(files)
    meta = {key: value for key, value in rows if key in ("tag", "commit")}
    digests = {key: value for key, value in rows if key not in ("tag", "commit")}
    if not TAG.match(meta.get("tag", "")) or not COMMIT.match(meta.get("commit", "")) or not digests:
        raise Unreadable(f"{TABLE}: needs a `tag vX.Y.Z` row, a `commit <40 hex>` row and the file digests")
    return meta, digests


def problems(files: tool_files.Files) -> List[str]:
    """Why vendor/ratchets is not as recorded: an added, missing or edited file (one sentence each)."""
    _, recorded = read_table(files)
    present = vendored_files(files)
    out = [f"{VENDOR}/{p}: not in {TABLE} (an added file)" for p in present if p not in recorded]
    for path, want in sorted(recorded.items()):
        full = files.path(VENDOR, path)
        if not files.is_file(full):
            out.append(f"{VENDOR}/{path}: missing")
        elif digest_of(files.read_bytes(full)) != want:
            out.append(f"{VENDOR}/{path}: edited here (digest differs from {TABLE}): fix it in the library, tag, then `sync` the tag")
    return out


def moved_problems(files: tool_files.Files) -> List[str]:
    """Each file the library holds that is back in this repository, one sentence each."""
    return [f"{path} is back: {where} (vendor/ratchets) holds it now; delete the copy and fix it in the library"
            for path, where in sorted(MOVED.items()) if files.exists(path)]


class Library:
    """A checkout of the library, asked through git."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], directory: str) -> None:
        self.runner, self.env, self.directory = runner, env, directory

    def git(self, *args: str) -> tool_process.Captured:
        done = self.runner.capture(tool_process.Command(["git", "-C", self.directory, *args], self.env))
        if done.code != 0:
            raise Unreadable(f"git -C {self.directory} {' '.join(args)}: {done.stderr.strip()}")
        return done

    def commit_of(self, tag: str) -> str:
        """The commit a release tag names (an annotated tag peeled)."""
        return self.git("rev-parse", f"{tag}^{{commit}}").stdout.strip()

    def archive(self, tag: str) -> Dict[str, Tuple[bytes, int]]:
        """{path from the library's root: (bytes, permission bits)} of PATHS at `tag`."""
        return members_of(self.git("archive", "--format=tar", tag, *PATHS).stdout_bytes)

    def held_paths(self, tag: str) -> List[str]:
        """Those of PATHS `tag` holds."""
        return self.git("ls-tree", "--name-only", tag, "--", *PATHS).stdout.splitlines()

    def tags(self) -> List[str]:
        return self.git("tag", "--list", "v*").stdout.split()


def members_of(archive: bytes) -> Dict[str, Tuple[bytes, int]]:
    """{path: (bytes, permission bits)} of every file of a tar archive, bytecode caches left out."""
    out: Dict[str, Tuple[bytes, int]] = {}
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        for member in tar.getmembers():
            extracted = tar.extractfile(member) if member.isfile() and not any(part in IGNORED for part in member.name.split("/")) else None
            if extracted:
                out[member.name] = (extracted.read(), member.mode & 0o777)
    return out


def newer_than(names: Sequence[str], tag: str) -> List[str]:
    """The `vX.Y.Z` names after `tag`, by version."""
    def version(name: str) -> Tuple[int, ...]:
        return tuple(int(part) for part in name[1:].split("."))
    return sorted((name for name in names if TAG.match(name) and version(name) > version(tag)), key=version)


def missing_from(held: Sequence[str]) -> List[str]:
    """The PATHS a release holding only `held` lacks."""
    return [path for path in PATHS if path not in held]


def refuse_unvendorable(library: Library, tag: str) -> None:
    """Unreadable when `tag` is no release tag, or lacks a path this checkout vendors (Library parity #83: v0.60.0 predates
    jvm/test-support, and five jobs each died on `git archive`'s pathspec error)."""
    if not TAG.match(tag):
        raise Unreadable(f"{tag!r} is no release tag (vX.Y.Z)")
    missing = missing_from(library.held_paths(tag))
    if missing:
        raise Unreadable(f"{tag} cannot be vendored here: it has no {', '.join(missing)}, which this checkout reads; pick a newer release")


def sync(files: tool_files.Files, library: Library, tag: str) -> int:
    """Replace vendor/ratchets with `tag`'s trees and record them; the number of files."""
    refuse_unvendorable(library, tag)
    commit = library.commit_of(tag)
    archived = library.archive(tag)
    if not any(p.startswith("python/ratchets/") for p in archived):
        raise Unreadable(f"{tag} holds no python/ratchets: nothing to vendor")
    files.remove_tree(VENDOR)
    for path, (data, mode) in archived.items():
        files.make_directories(os.path.dirname(files.path(VENDOR, path)))
        files.replace_bytes(files.path(VENDOR, path), data, mode)
    rows = [f"tag\t{tag}", f"commit\t{commit}"] + [f"{p}\t{digest_of(archived[p][0])}" for p in sorted(archived)]
    files.write_text(files.path(TABLE), HEADER + "\n".join(rows) + "\n")
    return len(archived)


def library_problems(files: tool_files.Files, library: Library) -> Tuple[List[str], List[str]]:
    """(problems, notes) against a library checkout: the recorded tag must still name the recorded commit."""
    meta, _ = read_table(files)
    actual = library.commit_of(meta["tag"])
    bad = [] if actual == meta["commit"] else [f"{meta['tag']} names {actual[:8]} in {library.directory}, {TABLE} records {meta['commit'][:8]}"]
    newer = newer_than(library.tags(), meta["tag"])
    return bad, ([f"a newer release exists: {', '.join(newer)} (`sync`, then the library's bin/parity)"] if newer else [])


def option(argv: Sequence[str], name: str, default: str) -> str:
    return argv[argv.index(name) + 1] if name in argv else default


def check(files: tool_files.Files, library: Library) -> int:
    """Print what is not as recorded, and any newer release: 1 when something is not, else 0."""
    found: List[str] = problems(files) + moved_problems(files)
    notes: List[str] = []
    if files.exists(os.path.join(library.directory, ".git")):
        extra, notes = library_problems(files, library)
        found += extra
    print("\n".join(found + notes) or "ratchets-library: vendor/ratchets as recorded")
    return 1 if found else 0


def run(argv: Sequence[str], files: tool_files.Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    library = Library(runner, env, option(argv, "--library", env.get("RATCHETS_LIBRARY") or env["HOME"] + "/projects/ratchets"))
    if argv[:1] == ["sync"] and len(argv) >= 2:
        print(f"ratchets-library: {sync(files, library, argv[1])} files vendored from {library.directory} at {argv[1]}")
        return 0
    if argv[:1] == ["vendorable"] and len(argv) >= 2:
        refuse_unvendorable(library, argv[1])
        print(f"ratchets-library: {argv[1]} can be vendored")
        return 0
    if argv[:1] == ["check"]:
        return check(files, library)
    print(__doc__)
    return 2


def main(argv: Sequence[str]) -> int:
    """The composition root: this checkout's files and its git's runner and environment."""
    git = tool_git.Git.here(".")
    try:
        return run(argv, tool_files.Files.here(), git.runner, git.env)
    except Unreadable as error:
        print(f"ratchets-library: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
