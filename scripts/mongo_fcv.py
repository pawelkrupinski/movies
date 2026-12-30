#!/usr/bin/env python3
"""Show prod Mongo's server version and featureCompatibilityVersion, and raise it to 9.0 once the burn-in week is over

prod mongo-1 runs MongoDB 9.0.9 (upgraded 2026-12-30) with featureCompatibilityVersion still 8.3. The owner raises it
after a one-week burn-in; after that, going back to 8.3 means restoring a dump.

  scripts/mongo-fcv
      read-only: the server version (buildInfo.version), the FCV (with targetVersion / previousVersion when a change is
      in progress) and what the next step is
  scripts/mongo-fcv --raise 9.0
      exactly that argument (anything else exits 2 before a credential is asked). Refused (exit 1, says why) unless the
      server version starts with "9.0.", the FCV is exactly 8.3 with no change in progress (a half-done change to 9.0
      is resumed: setFeatureCompatibilityVersion is resumable) and today is on or after 2027-01-06. Then runs
      setFeatureCompatibilityVersion "9.0" with confirm:true, reads it back and prints it. A second run reports 9.0
      already and changes nothing.

One Touch ID, one tunnel: the tool runs itself again under scripts/with-prod-mongo.sh --both (the harness of
scripts/prod-ops.sh); everything runs as root (MONGO_ROOT_URI). Tests: scripts/mongo_fcv_test.py."""
from __future__ import annotations

import datetime
import json
import os
import sys
from typing import Callable, List, Mapping, NamedTuple, NoReturn, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
import tool_process  # noqa: E402

TOOL = "mongo-fcv"
WITH_PROD_MONGO = os.path.join(HERE, "with-prod-mongo.sh")
MONGOSH_AT = os.path.join(HERE, "local-mirror", "mongosh-at.sh")
TARGET = "9.0"
SERVER_PREFIX = "9.0."
CURRENT_FCV = "8.3"
# One week after the 2026-12-30 upgrade to 9.0.9: raising the FCV is the point of no return (downgrade = restore a dump).
BURN_IN_ENDS = datetime.date(2027, 1, 6)
READ_JS = """
  const f = db.adminCommand({ getParameter: 1, featureCompatibilityVersion: 1 }).featureCompatibilityVersion;
  print(JSON.stringify({ version: db.adminCommand({ buildInfo: 1 }).version, fcv: f }));"""
RAISE_JS = 'print(JSON.stringify(db.adminCommand({ setFeatureCompatibilityVersion: "9.0", confirm: true })))'


class Fcv(NamedTuple):
    version: str
    target: Optional[str]
    previous: Optional[str]


class ServerState(NamedTuple):
    server: str
    fcv: Fcv


class Verdict(NamedTuple):
    """`raise_now`: setFCV may run; `refusal`: why not (None when it may run or nothing is left to do)."""
    raise_now: bool
    refusal: Optional[str]
    note: str


def parse_state(text: str) -> ServerState:
    raw = json.loads(text)
    f = raw["fcv"]
    return ServerState(raw["version"], Fcv(f["version"], f.get("targetVersion"), f.get("previousVersion")))


def describe(reading: ServerState) -> str:
    f = reading.fcv
    extra = "".join(f", {k} {v}" for k, v in (("targetVersion", f.target), ("previousVersion", f.previous)) if v)
    return f"server {reading.server}, featureCompatibilityVersion {f.version}{extra}"


def decide(reading: ServerState, today: datetime.date) -> Verdict:
    f = reading.fcv
    if f.version == TARGET and f.target is None:
        return Verdict(False, None, f"featureCompatibilityVersion is already {TARGET}; nothing to do")
    if not reading.server.startswith(SERVER_PREFIX):
        return Verdict(False, f"server version {reading.server} does not start with {SERVER_PREFIX}", "")
    resuming = f.version == CURRENT_FCV and f.target == TARGET
    if f.version != CURRENT_FCV or (f.target is not None and not resuming):
        return Verdict(False, f"featureCompatibilityVersion must be exactly {CURRENT_FCV} with no change in progress "
                              f"(or a change to {TARGET} to resume): {describe(reading)}", "")
    if today < BURN_IN_ENDS:
        return Verdict(False, f"the burn-in lasts until {BURN_IN_ENDS} (today {today})", "")
    return Verdict(True, None, f"raising featureCompatibilityVersion to {TARGET}" + (" (resuming)" if resuming else ""))


def next_step(verdict: Verdict) -> str:
    if verdict.raise_now:
        return f"ready; to raise it: scripts/mongo-fcv --raise {TARGET}"
    return f"next step: not yet, {verdict.refusal}" if verdict.refusal else verdict.note


class Outcome(NamedTuple):
    """What a run does after the reading: say `message` on `stream` (a name in sys), set the FCV when `raise_now`."""
    code: int
    message: str
    stream: str
    raise_now: bool


def decide_outcome(raising: bool, verdict: Verdict) -> Outcome:
    if not raising:
        return Outcome(0, next_step(verdict), "stdout", False)
    if verdict.refusal:
        return Outcome(1, f"[{TOOL}] REFUSED: {verdict.refusal}", "stderr", False)
    return Outcome(0, verdict.note, "stdout", verdict.raise_now)


def last_line(text: str) -> str:
    lines = text.splitlines()
    return lines[-1] if lines else ""


class FcvTool:
    def __init__(self, env: Mapping[str, str], runner: tool_process.Runner) -> None:
        self.env, self.runner = env, runner

    def as_root(self, js: str) -> str:
        """The last line mongosh printed as root (it prints warnings first); the tool ends with mongosh's status."""
        command = tool_process.Command([MONGOSH_AT, self.env["MONGO_ROOT_URI"], "--quiet", "--eval", js], dict(self.env),
                                       stderr_through=True)
        done = self.runner.capture(command)
        if done.code != 0:
            raise SystemExit(done.code)
        return last_line(done.stdout)

    def run(self, raising: bool, today: datetime.date) -> int:
        reading = parse_state(self.as_root(READ_JS))
        print(describe(reading), flush=True)
        outcome = decide_outcome(raising, decide(reading, today))
        print(outcome.message, file=getattr(sys, outcome.stream))
        if outcome.raise_now:
            print(self.as_root(RAISE_JS))
            print(f"== after: {describe(parse_state(self.as_root(READ_JS)))}")
        return outcome.code


def main(argv: List[str], env: Mapping[str, str], replace: Callable[[Sequence[str]], NoReturn],
         wall: Callable[[], float]) -> int:
    if argv[:1] in (["-h"], ["--help"]):
        print(__doc__)
        return 0
    if argv not in ([], ["--raise", TARGET]):
        print(__doc__, file=sys.stderr)
        return 2
    if not env.get("PROD_OPS_TUNNELLED"):
        # One Touch ID, one tunnel: with-prod-mongo.sh runs this tool again with both URIs rewritten to the tunnel.
        replace([WITH_PROD_MONGO, "--both", "env", "PROD_OPS_TUNNELLED=1", sys.executable, os.path.abspath(__file__), *argv])
    today = datetime.datetime.fromtimestamp(wall()).date()  # read once per run
    return FcvTool(env, tool_process.SubprocessRunner()).run(bool(argv), today)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), machine.replace, machine.wall))
