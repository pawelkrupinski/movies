"""GITHUB THROUGH `gh`, the one way the Python tools ask it (scripts/lib): every call bounded (a hung API read is no
answer, never a step waiting out its job's timeout), its stderr passed on unless asked to be quiet, and a read that
fails told apart from one that answered -- `read` gives None for a failed call, never an empty answer.

  GitHub(runner, env, files).read(["api", "repos/o/r/commits/x", "--jq", ".sha"], timeout=120) -> stdout, or None
  .json(["api", ...], timeout, quiet=True)                                               -> the parsed answer, or None when gh failed or said no JSON
  GitHub.here(files)                                                                      -> over this process's one subprocess runner and its environment
  .succeeds([...], timeout, quiet=True)                                                  -> whether gh exited 0
  .download(release, asset, dest, timeout)  `gh release download` of one asset to `dest`: whether it is there now
  .asset_names(release, timeout)            the release's asset names, or None when they could not be listed
  .fetch_gzipped(release, asset, path, timeout)  a gzipped asset unpacked into `path` atomically: whether it is there, non-empty

THE FAKE (CLAUDE.md, "Side effects live at the leaves"): `GitHub(InMemoryGh(api=..., releases=...), {}, Files.in_memory())` -- every rule
above is GitHub's own, shared; only the boundary differs. InMemoryGh is a runner answering `gh` as GitHub would from
what it holds: `api <path> [--jq <path>]` (a JSON value per path; the jq paths the tools use: `.a.b`, `.[]`,
`.a[].b`), `release view <tag> --json assets`, `release download <tag> -p <asset> -O <dest>`; anything else exits 1
saying it is not held. tool_github_contract_test.py holds GitHub alike over it and over a real `gh` process."""
from __future__ import annotations

import gzip
import os
import json
import sys
from dataclasses import dataclass
from typing import Any, BinaryIO, Dict, List, Mapping, Optional, Sequence, Tuple, cast

import atomic
import tool_git
import tool_process
from processes import machine
from seams.tool_files import Files


class GhProcess:
    """The `gh` process and the files a download lands in, one effect a call (GitHub decides, this does)."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], gh: str, files: Files) -> None:
        self.runner = runner
        self.env = env
        self.gh = gh
        self.files = files

    def capture(self, args: Sequence[str], timeout: float, input: Optional[str], closed_stdin: bool) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command([self.gh, *args], self.env, timeout=timeout, input=input,
                                                        closed_stdin=closed_stdin))

    def echo(self, stderr: str) -> None:
        sys.stderr.write(stderr)
        sys.stderr.flush()

    def make_parent(self, dest: str) -> None:
        self.files.make_directories(os.path.dirname(dest) or ".")

    def is_file(self, path: str) -> bool:
        return self.files.is_file(path)

    def discard(self, path: str) -> None:
        self.files.remove(path)

    def unpacked(self, packed: str, path: str) -> bool:
        return unpacked(packed, path)


def echoed(stderr: str, quiet: bool) -> bool:
    """Whether gh's stderr is passed on: it said something and the caller did not ask for quiet."""
    return bool(stderr) and not quiet


class GitHub:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: Files, gh: str = "gh") -> None:
        self.runner = runner
        self.env = env
        self.gh = gh
        self.process = GhProcess(runner, env, gh, files)

    @classmethod
    def here(cls, files: Files) -> "GitHub":
        env = machine.environment()
        return cls(tool_git.shared_runner(), env, files, env.get("KINOWO_GH") or "gh")

    def call(self, args: Sequence[str], timeout: float, quiet: bool = False, input: Optional[str] = None,
             closed_stdin: bool = False) -> tool_process.Captured:
        """`gh args`, bounded by `timeout`; `input` is what its stdin reads, `closed_stdin` a stdin that reads nothing."""
        done = self.process.capture(args, timeout, input, closed_stdin)
        if echoed(done.stderr, quiet):
            self.process.echo(done.stderr)
        return done

    def read(self, args: Sequence[str], timeout: float, quiet: bool = False) -> Optional[str]:
        done = self.call(args, timeout, quiet)
        return done.stdout if done.code == 0 else None

    def json(self, args: Sequence[str], timeout: float, quiet: bool = False, closed_stdin: bool = False) -> Any:
        """What gh answered, parsed: None when the call failed or its answer is no JSON."""
        done = self.call(args, timeout, quiet, closed_stdin=closed_stdin)
        return parsed_json(done.code, done.stdout)

    def succeeds(self, args: Sequence[str], timeout: float, quiet: bool = True) -> bool:
        return self.call(args, timeout, quiet).code == 0

    def download(self, release: str, asset: str, dest: str, timeout: float) -> bool:
        """One release asset into `dest` (replaced): False when absent or the download failed, quietly."""
        self.process.make_parent(dest)
        return self.succeeds(["release", "download", release, "-p", asset, "-O", dest, "--clobber"], timeout) \
            and self.process.is_file(dest)

    def asset_names(self, release: str, timeout: float, quiet: bool = False) -> Optional[List[str]]:
        """Every asset name of `release`; None when the listing failed -- never an empty release."""
        listed = self.read(["release", "view", release, "--json", "assets", "--jq", ".assets[].name"], timeout, quiet)
        return None if listed is None else [name for name in listed.split("\n") if name]

    def fetch_gzipped(self, release: str, asset: str, path: str, timeout: float) -> bool:
        """The gzipped `asset` downloaded beside `path` (`path`.gz) and unpacked into it whole or not at all, quietly:
        False when absent, failed, empty or not a whole gzip (a truncated download is no result) -- `path` then as it
        was, and the `.gz` never left behind."""
        packed = path + ".gz"
        try:
            return self.download(release, asset, packed, timeout) and self.process.unpacked(packed, path)
        finally:
            self.process.discard(packed)


def parsed_json(code: int, stdout: str) -> Any:
    """gh's answer parsed: None when it failed or said no JSON."""
    if code != 0:
        return None
    try:
        return json.loads(stdout)
    except ValueError:
        return None


def unpacked(packed: str, path: str) -> bool:
    """`packed` gunzipped over `path` atomically: whether it held a whole, non-empty gzip (else `path` is untouched)."""
    temporary = atomic.Temporary(path, None)
    with os.fdopen(temporary.descriptor, "wb") as plain:
        whole = gunzipped(packed, plain)
    temporary.finish(failed=not whole)
    return whole


def gunzipped(packed: str, plain: BinaryIO) -> bool:
    """`packed`'s bytes written into `plain`, a megabyte at a time: whether a whole gzip left something there."""
    try:
        with gzip.open(packed, "rb") as source:
            for chunk in iter(lambda: source.read(1 << 20), b""):
                plain.write(chunk)
        return plain.tell() > 0
    except (OSError, EOFError):
        return False


def jq_step(values: List[Any], step: str, path: str) -> List[Any]:
    if step == "[]":
        return [item for v in values for item in (cast(List[Any], v) if isinstance(v, list)
                                                  else list(cast(Dict[str, Any], v).values()) if isinstance(v, dict) else [])]
    if not step.replace("_", "").replace("-", "").isalnum():
        raise ValueError(f"jq path {path!r}: only .key and [] steps are held")
    return [cast(Dict[str, Any], v).get(step) if isinstance(v, dict) else None for v in values]


def jq_path(value: Any, path: str) -> List[Any]:
    """The values a jq path of `.key` and `[]` steps (`.assets[].name`) reads from `value`; ValueError for any other."""
    out: List[Any] = [value]
    for step in path.replace("[]", ".[]").split(".")[1:]:
        if step:
            out = jq_step(out, step, path)
    return out


def jq_text(values: List[Any]) -> str:
    """gh --jq's output: a string raw, anything else as JSON, one per line."""
    return "".join((v if isinstance(v, str) else json.dumps(v)) + "\n" for v in values)


class InMemoryGh:
    """A runner answering `gh` from memory: `api` paths -> JSON values, releases -> {asset name: bytes}."""

    def __init__(self, api: Optional[Mapping[str, Any]] = None,
                 releases: Optional[Mapping[str, Mapping[str, bytes]]] = None) -> None:
        self.api: Dict[str, Any] = dict(api or {})
        self.releases: Dict[str, Dict[str, bytes]] = {k: dict(v) for k, v in (releases or {}).items()}
        self.asked: List[List[str]] = []  # every gh argv it answered

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.asked.append(list(command.argv))
        answer = self.answer(list(command.argv)[1:])
        if answer.written:
            atomic.write_bytes(*answer.written)  # gh writes the file: the boundary's one effect
        return tool_process.Captured(answer.code, answer.stdout, answer.stderr)

    def run(self, command: tool_process.Command) -> int:
        return self.capture(command).code

    def answer(self, args: List[str]) -> "Reply":
        """What `gh args` says (and the file it would write, for a download)."""
        jq = args[args.index("--jq") + 1] if "--jq" in args else None
        if args[:1] == ["api"] and len(args) > 1:
            return self.api_answer(args[1], jq)
        if args[:2] in (["release", "view"], ["release", "download"]) and len(args) > 2:
            assets = self.releases.get(args[2])
            if assets is None:
                return Reply(1, "", "release not found\n")
            return self.view(assets, jq) if args[1] == "view" else self.download(assets, args)
        return Reply(1, "", f"InMemoryGh: `gh {' '.join(args)}` is not held\n")

    def api_answer(self, path: str, jq: Optional[str]) -> "Reply":
        if path not in self.api:
            return Reply(1, "", "gh: Not Found (HTTP 404)\n")
        value = self.api[path]
        return Reply(0, jq_text(jq_path(value, jq)) if jq else json.dumps(value) + "\n", "")

    @staticmethod
    def view(assets: Mapping[str, bytes], jq: Optional[str]) -> "Reply":
        value = {"assets": [{"name": name, "size": len(data)} for name, data in sorted(assets.items())]}
        return Reply(0, jq_text(jq_path(value, jq)) if jq else json.dumps(value) + "\n", "")

    @staticmethod
    def download(assets: Mapping[str, bytes], args: List[str]) -> "Reply":
        name, dest = args[args.index("-p") + 1], args[args.index("-O") + 1]
        if name not in assets:
            return Reply(1, "", f"no assets match the file pattern {name}\n")
        return Reply(0, "", "", (dest, assets[name]))


@dataclass(frozen=True)
class Reply:
    """One `gh` answer: its exit code, stdout and stderr, and the (path, bytes) it writes, if any."""
    code: int
    stdout: str
    stderr: str
    written: Optional[Tuple[str, bytes]] = None
