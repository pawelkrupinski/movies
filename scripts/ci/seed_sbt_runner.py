#!/usr/bin/env python3
"""Put the pinned sbt runner into the runner's tool cache, where sbt/setup-sbt looks first, so that setup-sbt itself downloads nothing
Put the pinned sbt runner into the runner's tool cache, where sbt/setup-sbt looks first, so that setup-sbt itself
downloads nothing. Every `uses: sbt/setup-sbt@` step comes right after this one (SetupSbtRunnerPinSpec).
Usage: scripts/ci/seed-sbt-runner.sh [version] [sha256]   (defaults: the pin below, the job image's runner)

setup-sbt's own download is a single `curl -sL` with no retry. On a GitHub-hosted runner whose DNS blinked, it failed a
convergence leg (curl exit 6 = could not resolve host; Identity model convergence #1195, 2026-11-16). This downloads
through fetch-verified.sh instead, which retries for minutes and checks the release's sha256. A download that still
fails is named by its curl exit code, so the next occurrence says what broke.
A zip already at $RUNNER_TEMP/_sbt-seed whose checksum matches (restored from actions/cache by
.github/actions/seed-sbt-runner) is used with no download at all.
A runner whose image already holds the runner (`SBT_RUNNER_URL` in the job image) does nothing here.
Env: RUNNER_TOOL_CACHE, RUNNER_TEMP (set by the runner); FETCH_* as fetch-verified.sh.
Test: scripts/ci/seed_sbt_runner_test.py."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, os.pardir, "lib"))
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

VERSION = "2.0.10"
SHA256 = "6ff28e1dea38d1de48ea3d4e903f0380b85b19f945a103e30ec4298717c90cd7"
CURL_WHY = {6: "could not resolve the host (DNS)", 7: "could not connect", 28: "timed out",
            22: "the server answered an HTTP error", 56: "the connection died while receiving",
            35: "the TLS handshake failed"}


def download_failure(version: str, url: str, code: int) -> str:
    return (f"::error::sbt runner {version}: the download of {url} failed after its retries: "
            f"curl exit {code}, {CURL_WHY.get(code, f'exit {code}')}")


def missing(env: Mapping[str, str], name: str) -> bool:
    return not env.get(name)


class Seeding:
    """What the seed does to the world: the verified fetch, the unpack, and the files around them (the leaves)."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> None:
        self.runner, self.env, self.files = runner, env, files

    def fetch(self, zip_path: str, url: str, sha256: str) -> int:
        return self.runner.run(tool_process.Command([os.path.join(HERE, "fetch-verified.sh"), zip_path, url, sha256],
                                                    self.env))

    def unpack(self, zip_path: str, target: str) -> int:
        self.files.make_directories(target)
        return self.runner.run(tool_process.Command(["unzip", "-q", "-o", zip_path, "-d", target], self.env))

    def record_verified(self) -> None:
        if self.env.get("GITHUB_OUTPUT"):
            self.files.append_text(self.env["GITHUB_OUTPUT"], "zip=verified\n")


def seed(version: str, sha256: str, env: Mapping[str, str], seeding: Seeding) -> int:
    toolpath = os.path.join(env["RUNNER_TOOL_CACHE"], "sbt", version)
    launcher = os.path.join(toolpath, "sbt/bin/sbt")
    if seeding.files.is_file(launcher):
        print(f"sbt runner {version}: already in the tool cache ({toolpath})")
        return 0
    zip_path = os.path.join(env["RUNNER_TEMP"], "_sbt-seed", f"sbt-{version}.zip")
    url = f"https://github.com/sbt/sbt/releases/download/v{version}/sbt-{version}.zip"
    fetched = seeding.fetch(zip_path, url, sha256)
    if fetched != 0:
        print(download_failure(version, url, fetched), file=sys.stderr)
        return fetched
    seeding.record_verified()
    unpacked = seeding.unpack(zip_path, toolpath)
    if unpacked != 0:
        return unpacked
    if not seeding.files.is_file(launcher):
        print(f"::error::sbt runner {version}: {zip_path} holds no runner launcher (sbt/bin/sbt)", file=sys.stderr)
        return 1
    print(f"sbt runner {version}: seeded into the tool cache ({toolpath})")
    return 0


def main(argv: List[str], env: Mapping[str, str], seeding: Seeding) -> int:
    for name in ("RUNNER_TOOL_CACHE", "RUNNER_TEMP"):
        if missing(env, name):
            print(f"seed-sbt-runner.sh: {name} unset", file=sys.stderr)
            return 1
    version = argv[0] if argv else VERSION
    sha256 = argv[1] if len(argv) > 1 else SHA256
    return seed(version, sha256, env, seeding)


if __name__ == "__main__":
    environment = machine.environment()
    sys.exit(main(sys.argv[1:], environment,
                  Seeding(tool_git.shared_runner(), environment, tool_files.Files.here())))
