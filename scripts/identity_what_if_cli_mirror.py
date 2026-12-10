"""THE MIRROR a what-if reads (scripts/identity_what_if_cli.py; its header's "A MIRROR CHANGING UNDER THE RUN"): its
generation (scripts/local-mirror/freshness --generation: the seed generation and the tail position's digest), pinned
before the base and compared after each side; THE FENCE holding its tailer for the run (scripts/local-mirror/
fence-rule.js: `<expiry> run|linger|drain` in `<fence dir>/what-if-<pid>`, written whole: a `.part` renamed), lingering
once the sides are read; and THE DRAIN of a mirror far behind before it is fenced."""
from __future__ import annotations

import hashlib
import os
import re
import sys
import time
from typing import List, Optional, Tuple

from identity_what_if_cli_context import Context, Exit, alive
from identity_what_if_cli_mirror_values import (DIGITS, FenceFate, behind_of_state, field_of, fence_fate, is_expired,
                                                is_fence_name, needs_drain, parse_fence, tail_position_and_behind,
                                                tail_state_of)
import tool_process  # (scripts/lib, on the path the context put it on)



class Mirror:
    def __init__(self, ctx: Context) -> None:
        self.ctx = ctx
        self.root = ctx.env.get("KINOWO_MIRROR_FENCE_DIR") or os.path.join(ctx.env.get("HOME", ""), ".cache", "kinowo",
                                                                           "mirror-fence")
        self.linger_minutes = int(ctx.knob("KINOWO_WHAT_IF_FENCE_LINGER_MINUTES", "20"))
        self.drain_minutes = int(ctx.knob("KINOWO_WHAT_IF_DRAIN_MINUTES", "20"))
        self.drain_wait = int(ctx.knob("KINOWO_WHAT_IF_DRAIN_WAIT_SECONDS", "900"))
        self.drain_poll = float(ctx.knob("KINOWO_WHAT_IF_DRAIN_POLL_SECONDS", "10"))
        self.fences: List[str] = []

    def freshness(self, cc: str, what: str) -> Tuple[int, str, str]:
        argv = [os.path.join(self.ctx.repo, "scripts/local-mirror/freshness"), cc, "--quiet", what]
        done = self.ctx.runner.capture(tool_process.Command(argv, self.ctx.env))
        return done.code, done.stdout, done.stderr

    def generation(self, cc: str) -> str:
        """`<seed generation>-tail<digest of the tail position>`, or the bare `seeding` / `reseed-due`; exit 2 when the
        mirror does not answer or reports no generation."""
        code, report, err = self.freshness(cc, "--generation")
        sys.stderr.write(err)
        sys.stderr.write("".join(line + "\n" for line in report.rstrip("\n").split("\n")
                                 if line and not re.match(r"^(GENERATION|TAIL) ", line)))
        if code == 2:
            self.ctx.log(f"{cc}: the local prod mirror does not answer (scripts/local-mirror/freshness)")
            raise Exit(2)
        gen, tail = field_of(report, "GENERATION", cc, 2), field_of(report, "TAIL", cc, 2)
        if not gen:
            self.ctx.harness_error(f"{cc}: mirror not ready: freshness reported no seed generation")
            raise Exit(2)
        if gen in ("seeding", "reseed-due"):
            return gen
        if not tail:
            self.ctx.harness_error(f"{cc}: mirror not ready: freshness reported no tail position")
            raise Exit(2)
        return f"{gen}-tail{hashlib.sha1(tail.encode()).hexdigest()[:12]}"

    def ready(self, cc: str) -> str:
        """The generation a run of `cc` pins itself to; exit 2 while a seed is in flight or due."""
        gen = self.generation(cc)
        if gen == "seeding":
            self.ctx.harness_error(f"{cc}: mirror not ready: a seed is in flight (or died, leaving a torn copy): its "
                                   "collections are fragments until it finishes -- wait for scripts/local-mirror/"
                                   f"freshness {cc} to stop warning, then run again")
            raise Exit(2)
        if gen == "reseed-due":
            self.ctx.harness_error(f"{cc}: mirror not ready: its stream state is gone and a re-seed is due -- wait for "
                                   f"it to finish (scripts/local-mirror/freshness {cc}), then run again")
            raise Exit(2)
        return gen

    def unchanged(self, cc: str, pinned: str, when: str) -> bool:
        """Whether the mirror is still at `pinned`; said as a HARNESS ERROR when it re-seeded or tailed a write since."""
        now = self.generation(cc)
        if now == pinned:
            return True
        if now.split("-tail")[0] == pinned.split("-tail")[0]:
            self.ctx.harness_error(
                f"{cc}: the mirror tailed a write during the run (generation {pinned} before the base, {now} {when}): "
                "the sides read different corpora, so no take is reported moved and nothing is recorded -- its fence "
                "did not hold (is the mirror service running a checkout with scripts/local-mirror/fence-rule.js? a "
                "fence older than its limits?); run again")
        else:
            self.ctx.harness_error(
                f"{cc}: the mirror was re-seeded during the run (generation {pinned} before the base, {now} {when}): "
                "the sides read different corpora, so no take is reported moved and nothing is recorded -- run again "
                f"once scripts/local-mirror/freshness {cc} is quiet")
        return False

    def tail_state(self, cc: str) -> Optional[Tuple[str, str]]:
        """(tail position, seconds behind or `?`) from freshness's report whatever its exit (a warning still reports)."""
        _, report, _ = self.freshness(cc, "--tail")
        return tail_state_of(report, cc, self.now())

    def now(self) -> int:
        return int(time.time())

    def fence_dir(self, cc: str) -> str:
        return os.path.join(self.root, "kinowo" if cc == "pl" else f"kinowo_{cc}")

    def put(self, path: str, expiry: int, kind: str) -> None:
        with open(path + ".part", "w") as f:
            f.write(f"{expiry} {kind}\n")
        os.replace(path + ".part", path)

    def fence(self, cc: str) -> None:
        """`cc`'s tailer held for this run, after the drain when the mirror is far behind."""
        directory = self.fence_dir(cc)
        os.makedirs(directory, exist_ok=True)
        self.other_runs(directory)
        Drain(self, cc, directory).run()
        path = os.path.join(directory, f"what-if-{self.ctx.pid}")
        self.put(path, self.now() + 4 * 3600, "run")
        self.fences.append(path)

    def linger(self) -> None:
        """Every fence of this run turned into a `linger` one: a rerun within it reads the same copy."""
        now = self.now()
        for path in self.fences:
            self.relax(path, now)
        self.fences = []

    def relax(self, path: str, now: int) -> None:
        if is_file(path):
            self.put(path, now + self.linger_minutes * 60, "linger")

    def other_runs(self, directory: str) -> List[str]:
        """The live `run` fences in `directory` but this run's, a dead run's and every expired fence removed."""
        now = self.now()
        names = [self.holder(directory, name, now) for name in fence_names(directory)]
        return [name for name in names if name]

    def holder(self, directory: str, name: str, now: int) -> Optional[str]:
        """`name` when it is another live run's fence; a dead run's and an expired fence removed."""
        path = os.path.join(directory, name)
        if not is_file(path):
            return None
        expiry, kind = parse_fence(first_line(path))
        pid = name[len("what-if-"):]
        fate = fence_fate(is_expired(expiry, now), kind, kind == "linger" or alive(pid), pid == str(self.ctx.pid))
        if fate is FenceFate.REMOVE:
            remove(path)
        return name if fate is FenceFate.OTHER_RUN else None


def fence_names(directory: str) -> List[str]:
    return sorted(filter(is_fence_name, os.listdir(directory)))


def is_file(path: str) -> bool:
    return os.path.isfile(path)


def first_line(path: str) -> str:
    try:
        with open(path) as f:
            return f.readline()
    except OSError:
        return ""


def remove(path: str) -> None:
    try:
        os.remove(path)
    except OSError:
        pass


class Drain:
    """THE DRAIN of one country's mirror: past KINOWO_WHAT_IF_DRAIN_MINUTES behind, every other run's fence waited
    for, then -- this run's `drain` fence lifting every linger -- the tail's backlog; each wait bounded."""

    def __init__(self, mirror: Mirror, cc: str, directory: str) -> None:
        self.mirror, self.ctx, self.cc, self.directory = mirror, mirror.ctx, cc, directory
        self.started = self.ctx.seconds()

    def waited(self) -> int:
        return self.ctx.seconds() - self.started

    def run(self) -> None:
        behind = behind_of_state(self.mirror.tail_state(self.cc))
        if needs_drain(behind, self.mirror.drain_minutes):
            self.drain(behind)

    def drain(self, behind: str) -> None:
        self.ctx.log(f"{self.cc}: the mirror is {int(behind) // 60} min behind (past {self.mirror.drain_minutes}): "
                     "draining the tail's backlog before fencing")
        if self.others_gone():
            self.mirror.put(os.path.join(self.directory, f"what-if-{self.ctx.pid}"),
                            self.mirror.now() + self.mirror.drain_wait + 60, "drain")
            self.backlog()

    def others_gone(self) -> bool:
        """Whether every other run's fence went within the wait (False: said, fenced undrained)."""
        others = self.mirror.other_runs(self.directory)
        while others:
            listed = "".join(o + " " for o in others)
            if self.waited() >= self.mirror.drain_wait:
                self.ctx.log(f"{self.cc}: other runs still hold the tail after {self.mirror.drain_wait}s ({listed}): "
                             "fencing an undrained copy")
                return False
            self.ctx.log(f"{self.cc}: waiting for the runs holding the tail to end: {listed}")
            self.ctx.sleep(self.mirror.drain_poll)
            others = self.mirror.other_runs(self.directory)
        return True

    def backlog(self) -> None:
        """Waited for until behind by under 2 min, or the tail's position standing still for 3 polls."""
        last, still = "", 0
        while True:
            position, behind = tail_position_and_behind(self.mirror.tail_state(self.cc))
            still = still + 1 if position == last else 0
            if self.drained(behind, still):
                return
            last = position
            self.ctx.sleep(self.mirror.drain_poll)

    def drained(self, behind: str, still: int) -> bool:
        """Whether the backlog wait ends here: no tail to read, drained (said), or out of time (said)."""
        if not DIGITS.match(behind):
            return True
        if int(behind) < 120 or still >= 3:
            self.ctx.log(f"{self.cc}: drained ({behind}s behind) in {self.waited()}s")
            return True
        if self.waited() >= self.mirror.drain_wait:
            self.ctx.log(f"{self.cc}: the tail did not drain in {self.mirror.drain_wait}s ({behind}s behind): "
                         "fencing as it is")
            return True
        return False
