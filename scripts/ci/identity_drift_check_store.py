"""THE DRIFT CHECK'S KEYS AND STORE (identity_drift_check.py, "THE STORE" and "THE HEAD'S REPLAY IS A FUNCTION OF ITS
INPUTS" in its header): what a replay reads at a commit (`replay_tree_of`), the recording's key, the asset names, and the
release a run reads results from and stores them on -- never failing the check."""
from __future__ import annotations

import gzip
import hashlib
import os
from dataclasses import dataclass
from typing import List, Mapping, Optional

from seams.tool_files import Files
from vcs import tool_github
import tool_process

# The top-level directories no build of worker/Test reads (infra and scripts each keep a part: below)
OUTSIDE = {"docs", ".claude", ".github", "web", "e2e", "ios", "android", "page-tests-playwright", "eslint-rules", "tools"}
CHECK = "scripts/ci/identity-drift-check.sh"


def sha24(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8", "surrogateescape")).hexdigest()[:24]


def lines_key(*lines: str) -> str:
    """`printf '%s\\n' <lines> | sha256sum | cut -c1-24`."""
    return sha24("".join(f"{line}\n" for line in lines))


def is_the_check(path: str) -> bool:
    """The check's own files: its entry and its Python modules (not their self-tests)."""
    if path == CHECK:
        return True
    name = os.path.basename(path)
    return path.startswith("scripts/ci/identity_drift_") and name.endswith(".py") and not name.endswith("_test.py")


def replay_input(path: str) -> bool:
    """Whether a tracked path is an input of the replay: the whole tree but what no build of worker/Test reads -- an
    exclusion list, never an inclusion list, so a path added anywhere else costs a replay, never a stale reading."""
    top = path.split("/", 1)[0]
    if path == top:
        return path.endswith(".sbt") or path in (".jvmopts", ".sbtopts")
    if top in OUTSIDE:
        return False
    if top == "infra":
        return path.startswith("infra/jvm/")  # build.sbt reads infra/jvm/
    if top == "scripts":
        return is_the_check(path)
    return True


@dataclass
class Keys:
    """The replay's inputs at a commit, and the recording's key; assets named by them."""
    root: str
    cc: str
    runner: tool_process.Runner
    env: Mapping[str, str]
    files: Files
    recording: str = ""

    def git(self, *args: str) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(["git", "-C", self.root, *args], self.env))

    def code_of(self, sha: str) -> str:
        listed = self.git("-c", "core.quotePath=false", "ls-tree", "-r", sha).stdout
        return lines_key(*replay_lines(listed))

    def recording_key(self, fixtures: str) -> str:
        cc = self.cc
        env_values = [self.env.get(f"KINOWO_CONVERGENCE_{k}", "") for k in ("PIN_CORPUS_RUN", "TREE_ASSET", "FILL_ASSETS")]
        paths = (f"{fixtures}/corpus/cinema-scrapes-{cc}.json.gz", f"{fixtures}/identity-unmatched/{cc}.json.gz",
                 f"{fixtures}/identity-unmatched/{cc}.inputs")
        self.recording = recording_digest(cc, env_values, [self.files.read_bytes(p) for p in paths if self.files.is_file(p)],
                                          enrichment_listing(self.files, fixtures, cc))
        return self.recording

    def asset(self, kind: str, code: str, seed: str) -> str:
        return f"drift-{kind}-{self.cc}-{seed}-{lines_key(code, self.recording, seed)}.tsv.gz"


def recording_digest(cc: str, env_values: List[str], blobs: List[bytes], listing: List[str]) -> str:
    """The recording's key: the country, the pinned inputs' names, the recording's files and the enrichment listing."""
    data = "".join(f"{v}\n" for v in (cc, *env_values)).encode() + b"".join(blobs)
    data += "".join(f"{line}\n" for line in listing).encode()
    return hashlib.sha256(data).hexdigest()[:24]


def temp_directory(env: Mapping[str, str]) -> str:
    """Actions' RUNNER_TEMP, else /tmp."""
    return env.get("RUNNER_TEMP") or "/tmp"


def replay_lines(listed: str) -> List[str]:
    """The `git ls-tree -r` lines of the replay's inputs."""
    return [line for line in listed.split("\n") if line and replay_input(line.split("\t", 1)[-1])]


def size_of(files: Files, path: str) -> int:
    """The file's size, 0 when it is not there."""
    return files.size(path) if files.is_file(path) else 0


def worth_keeping(release: str, exists: bool, size: int, already: bool) -> bool:
    """A result is stored when there is a store, a non-empty result and no copy of it there yet."""
    return bool(release) and exists and size > 0 and not already


def asset_kind(asset: str) -> str:
    """`drift-<kind>-<cc>-...`: the kind."""
    return asset[len("drift-"):].split("-", 1)[0]


def enrichment_listing(files: Files, fixtures: str, cc: str) -> List[str]:
    """`find enrichment-<cc> -type f -printf '%P %s\\n' | LC_ALL=C sort`, from the fixtures directory."""
    top = os.path.join(fixtures, f"enrichment-{cc}")
    found = [f"{os.path.relpath(path, top)} {files.size(path)}" for path in files.under(top)] if files.is_dir(top) else []
    return sorted(found, key=lambda s: s.encode())


class Store:
    """The release results are read from and stored on (DRIFT_STORE; empty: nothing stored or read)."""

    def __init__(self, release: str, root: str, cc: str, runner: tool_process.Runner, env: Mapping[str, str],
                 files: Files) -> None:
        self.files = files
        self.release = release
        self.root = root
        self.cc = cc
        self.runner = runner
        self.env = env
        self.names: List[str] = []
        self.github = tool_github.GitHub(runner, env, files)

    def list(self, assets_file: str) -> None:
        """The release's asset names into `assets_file`: an unreadable store is an empty one (every base replayed)."""
        self.names = []
        if self.release:
            self.names = self.github.asset_names(self.release, 120, quiet=True) or []
        self.files.write_text(assets_file, "".join(f"{name}\n" for name in self.names))

    def stored(self, asset: str) -> bool:
        return asset in self.names

    def fetch(self, asset: str, path: str) -> bool:
        """Whether the stored asset was fetched and unpacked into `path` (non-empty)."""
        if not self.release or not self.stored(asset):
            return False
        return self.github.fetch_gzipped(self.release, asset, path, 300)

    def ensure_release(self) -> None:
        """The store's release, created when it is not there."""
        if not self.github.succeeds(["release", "view", self.release], 120):
            self.script("gh-release.sh", "create", self.release, "--prerelease", "--title", "Identity drift store (rolling)",
                        "--notes", "The drift gate's flips per seed, keyed by identity code, recording and seed "
                        "(scripts/ci/identity-drift-check.sh). A cache, not a version of anything.")

    def prune(self, asset: str) -> None:
        """Room made for one more of the asset's kind (GitHub's 1000-asset cap)."""
        self.runner.run(tool_process.Command([os.path.join(self.root, "scripts/ci/release-store-prune.sh"), self.release,
                                              f"drift-{asset_kind(asset)}-{self.cc}-", "48",
                                              self.env.get("DRIFT_STORE_ASSETS") or "900"], self.env))

    def script(self, name: str, *args: str, timeout: Optional[float] = None) -> int:
        command = [os.path.join(self.root, "scripts/ci", name), *args]
        return self.runner.capture(tool_process.Command(command, self.env, timeout=timeout)).code

    def keep(self, path: str, asset: str) -> None:
        """Store a result -- room made first (release-store-prune.sh: GitHub's 1000-asset cap) -- never failing."""
        kept = worth_keeping(self.release, self.files.is_file(path), size_of(self.files, path), self.stored(asset))
        if not kept:
            return
        self.ensure_release()
        self.prune(asset)
        packed = os.path.join(temp_directory(self.env), asset)
        with gzip.open(packed, "wb") as out:  # a gzip file written for the upload: the one disk use left here
            out.write(self.files.read_bytes(path))
        if self.script("gh-release.sh", "upload", self.release, packed, "--clobber") != 0:
            print(f"::warning::identity drift ({self.cc}): could not store {asset} -- a later run resolves that base again",
                  flush=True)
