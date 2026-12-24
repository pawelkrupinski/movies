"""WHAT THE LOCAL IDENTITY TOOLS' CACHE FUNCTIONS SHARE (scripts/lib; scripts/identity-tools's variables, identity_log,
identity_gh and identity_put): the repository, the shared cache, the gh and git a call reads through, and a file
written whole or not at all. Every function of scripts/identity-tools that moved to Python takes one `Context`.

  Context.from_environment(env, repo)  the repository and the settings the shim passes (KINOWO_IDENTITY_CACHE,
                                       KINOWO_GH, KINOWO_GH_REPO, IDENTITY_TOOL, IDENTITY_FILLS, the bounds)
  ctx.log(text)                        `[<tool>] text` on stderr
  ctx.gh(seconds, *args)               (status, stdout) of gh, ended once it outlasts <seconds>
  ctx.git()                            tool_git.Git over the repository
  ctx.put(path, fill)                  `fill` writes <path> whole or not at all: a reader never sees it half written
  Failed(code)                         a function that failed: its status (the reason already said on stderr)"""
from __future__ import annotations

import os
import sys
from typing import BinaryIO, Callable, Mapping, MutableMapping, NamedTuple, Optional, Tuple

from vcs import gh_download
import tool_git
from seams.tool_files import Files

FIXTURES = "test/resources/fixtures/identity-unmatched"
JUDGEMENTS = "test/resources/fixtures/identity-judgements.tsv"


class Failed(Exception):
    def __init__(self, code: int = 1) -> None:
        super().__init__(code)
        self.code = code


class Settings(NamedTuple):
    """What the shim's environment says of the cache, the tool, the fills, gh and the bounds."""
    cache: str
    tool: str
    fills: str
    repository: str
    gh_binary: str
    gh_read: int
    gh_download: int
    lock_wait: int


def settings_of(env: Mapping[str, str], home: str) -> Settings:
    """The environment's settings, each with its default."""
    return Settings(
        cache=env.get("KINOWO_IDENTITY_CACHE") or os.path.join(home, ".cache/kinowo-identity"),
        tool=env.get("IDENTITY_TOOL") or "identity",
        fills=env.get("IDENTITY_FILLS") or "",
        repository=env.get("KINOWO_GH_REPO") or "pawelkrupinski/movies",
        gh_binary=env.get("KINOWO_GH") or "gh",
        gh_read=int(env.get("KINOWO_IDENTITY_GH_TIMEOUT") or 60),
        gh_download=int(env.get("KINOWO_IDENTITY_DOWNLOAD_TIMEOUT") or 1800),
        lock_wait=int(env.get("KINOWO_IDENTITY_LOCK_WAIT") or 3600))


class Context:
    def __init__(self, env: MutableMapping[str, str], repo: str, files: Optional[Files] = None) -> None:
        self.env = env
        self.repo = repo
        self.files = files or Files.here()
        settings = settings_of(env, os.path.expanduser("~"))
        self.cache, self.tool, self.fills, self.repository = settings.cache, settings.tool, settings.fills, settings.repository
        self.gh_binary, self.gh_read, self.gh_download = settings.gh_binary, settings.gh_read, settings.gh_download
        self.lock_wait = settings.lock_wait

    @classmethod
    def from_environment(cls, env: MutableMapping[str, str], repo: str) -> "Context":
        return cls(env, repo)

    def log(self, text: str) -> None:
        sys.stderr.write(f"[{self.tool}] {text}\n")
        sys.stderr.flush()

    def say(self, text: str) -> None:
        sys.stderr.write(text + "\n")
        sys.stderr.flush()

    def gh(self, seconds: int, *args: str) -> Tuple[int, str]:
        return gh_download.Io(self.files).captured(self.env, seconds, [self.gh_binary, *args], quiet=False)

    def download_artifact(self, run: str, name: str, into: str) -> bool:
        """`gh run download` of the run's artifact `name` into the directory `into`: whether gh finished (0), in the download timeout."""
        return gh_download.download(gh_download.Io(self.files), self.env, self.gh_download, [
            "run", "download", run, "-R", self.repository, "--name", name, "--dir", into]) == 0

    def git(self) -> tool_git.Git:
        return tool_git.Git(tool_git.shared_runner(), self.env, self.repo)

    def put(self, path: str, fill: Callable[[BinaryIO], bool]) -> bool:
        """`fill` writes <path>: whole, or not at all (a failed fill leaves nothing; two writers never interleave)."""
        directory = os.path.dirname(path)
        self.files.make_directories(directory)
        part = self.files.temporary_file(os.path.basename(path) + ".part.", "", parent=directory)
        with self.files.writer(part) as out:
            done = fill(out)
        if done:
            self.files.move(part, path)
        else:
            self.files.remove(part)
        return done
