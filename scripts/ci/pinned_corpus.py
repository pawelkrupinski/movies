#!/usr/bin/env python3
"""THE PINNED RECORDING'S SCRAPE CORPUS, for the e2e rows that hold it to the corpus-shape rules (.github/workflows/ci.yml's
`e2e (recorded-<cc>)` rows) and for a local run that should read what Main reads. No country's corpus is
checked in; the pinned recording's (hermetic-<cc>.txt on the convergence-fixtures release, `<run> <recorded at> <tree>`)
is archived by the pin itself as scrapes-<cc>-<run>.tar.gz on the permanent identity-recordings release
(convergence_publish_pin.py), so there is nothing to publish here: this tool reads it.

  pinned-corpus.sh plan                  `corpus-pins=<json of cc -> run>` on stdout (ci.yml's `scope` job appends it to
                                         $GITHUB_OUTPUT, the ONE place the run decides which recording every row reads);
                                         nothing, and a warning, when the pins cannot be read (a row then reads the pin itself)
  pinned-corpus.sh fetch [--pins JSON] <cc>...
                                         the countries' pinned corpora laid into ONE directory,
                                         $KINOWO_IDENTITY_CACHE/pinned-corpus/ (default ~/.cache/kinowo-identity), by
                                         identity-fetch-recording.sh --corpus-only, each unless the directory already holds
                                         that pin's (pinned-<cc>.run says which run it is); the directory on stdout, the
                                         value of KINOWO_IDENTITY_CORPUS_DIR. --pins is `plan`'s JSON: the run's one reading
                                         of the pins (without it the pins are read here)

Every read is scripts/lib/vcs/gh_download.py's: bounded, a failed one asked again with a doubling backoff. A fetch that still
fails is INFRASTRUCTURE, never a test result: it says so in the `Runner preflight` shape agentctl's ci-why classifies
as infra (`::error title=Runner preflight::... connection / release read ...`) and exits 1. 64 for usage."""
from __future__ import annotations

import json
import os
import sys
from typing import Callable, Dict, List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path[:0] = [os.path.join(ROOT, "lib")]
import tool_process  # noqa: E402
from cli import tool_countries  # noqa: E402
from processes import machine, tool_shell  # noqa: E402
from seams.tool_files import Files  # noqa: E402

CORPUS = os.path.join("pair", "test", "resources", "fixtures", "corpus")
FETCH = os.path.join(ROOT, "identity-fetch-recording.sh")


class Unreadable(Exception):
    """The pinned corpus could not be had: said as an infrastructure error."""


def pins_or(given: Optional[Dict[str, str]], load: Callable[[], Dict[str, str]]) -> Dict[str, str]:
    """The pins given, else the ones `load` reads."""
    return load() if given is None else given


def pinned_run(pins: Mapping[str, str], code: str) -> str:
    """The run a country's recording is pinned to; Unreadable when none is."""
    run = pins.get(code)
    if not run:
        raise Unreadable(f"no recording is pinned for {code} (hermetic-{code}.txt)")
    return run


def pins_of(texts: Mapping[str, str]) -> Dict[str, str]:
    """Each country's pinned run: the first word of its hermetic-<cc>.txt's first line; none for an empty one."""
    firsts = {code: text.split("\n")[0].split() for code, text in texts.items()}
    return {code: first[0] for code, first in firsts.items() if first}


class Pinned:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: Files) -> None:
        self.runner, self.env, self.files = runner, dict(env), files
        self.repo = env.get("KINOWO_REPO") or "pawelkrupinski/movies"
        self.release = env.get("FIXTURE_RELEASE_TAG") or "convergence-fixtures"
        cache = env.get("KINOWO_IDENTITY_CACHE") or os.path.join(env.get("HOME", "."), ".cache", "kinowo-identity")
        self.destination = os.path.join(cache, "pinned-corpus")
        self.corpus = os.path.join(self.destination, CORPUS)

    def pins(self) -> Dict[str, str]:
        """country code -> pinned recording run, from the release's hermetic-<cc>.txt assets."""
        with self.files.scratch("pins-") as directory:
            self.downloaded(directory)
            texts = {code: self.files.read_text_or(os.path.join(directory, f"hermetic-{code}.txt"), "")
                     for code in tool_countries.CODES}
            return pins_of(texts)

    def downloaded(self, directory: str) -> None:
        """The release's hermetic-<cc>.txt assets into `directory`; Unreadable when gh could not."""
        done = tool_shell.tool_capture(self.runner, self.env, tool_shell.CONVENTIONS, "gh-download",
                                       ["300", "release", "download", self.release, "-R", self.repo, "--pattern",
                                        "hermetic-*.txt", "--dir", directory, "--clobber"])
        if done.code != 0:
            raise Unreadable(f"could not read the pins of release {self.release} (gh_download status {done.code})")

    def fetch(self, codes: Sequence[str], pins: Optional[Dict[str, str]]) -> str:
        """The directory holding every country's pinned corpus: each laid in unless it already is."""
        pinned = pins_or(pins, self.pins)
        for code in codes:
            self.ensure_laid(code, pinned_run(pinned, code))
        return self.corpus

    def ensure_laid(self, code: str, run: str) -> None:
        """The country's corpus of the pinned run, laid in unless it already is."""
        if not self.laid(code, run):
            self.lay(code, run)

    def marker(self, code: str) -> str:
        """The file saying which run's corpus of the country is laid."""
        return os.path.join(self.corpus, f"pinned-{code}.run")

    def laid(self, code: str, run: str) -> bool:
        """Whether the directory already holds this pin's corpus of the country."""
        return self.files.read_text_or(self.marker(code), "").strip() == run and self.files.is_file(
            os.path.join(self.corpus, f"cinema-scrapes-{code}.json.gz"))

    def lay(self, code: str, run: str) -> None:
        done = self.runner.capture(tool_process.Command(
            [FETCH, "--corpus-only", run, self.destination, code], {**self.env, "GH_DOWNLOAD_RELEASE_EXISTS": "1"},
            stderr_through=True))
        if done.code != 0:
            raise Unreadable(f"{code}'s corpus of recording {run} could not be fetched (exit {done.code})")
        self.files.write_text(self.marker(code), run + "\n")


def usage() -> int:
    print(__doc__, file=sys.stderr)
    return 64


def plan(pinned: Pinned) -> int:
    try:
        print(f"corpus-pins={json.dumps(pinned.pins(), sort_keys=True)}")
    except Unreadable as why:
        print(f"::warning title=Runner preflight::{why}: each row reads its own pin", file=sys.stderr)
    return 0


def fetch(pinned: Pinned, args: List[str]) -> int:
    """`fetch [--pins JSON] <cc>...`: the corpus directory on stdout, usage when the countries are no countries."""
    with_pins = args[1:2] == ["--pins"]
    pins = json.loads(args[2]) if with_pins and len(args) > 2 and args[2] else None
    codes = args[3:] if with_pins else args[1:]
    if not codes or not all(code in tool_countries.CODES for code in codes):
        return usage()
    print(pinned.fetch(codes, pins))
    return 0


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    """The composition root: the processes and the disk."""
    pinned = Pinned(tool_process.SubprocessRunner(), env, Files.here())
    args: List[str] = list(argv)
    try:
        if args == ["plan"]:
            return plan(pinned)
        if args[:1] == ["fetch"]:
            return fetch(pinned, args)
    except Unreadable as why:
        print(f"::error title=Runner preflight::INFRASTRUCTURE, not a test result: {why} -- connection or release read "
              "error; a re-run of the failed job answers it", file=sys.stderr)
        return 1
    return usage()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment())))
