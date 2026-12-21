"""THE SCRIPTS' OWN SELF-TESTS (scripts/hooks/pre-push's header: `scripttests`): scripts/run-script-tests over what the
push changed -- natively, with the floor bash 3.2 over the bash the push touches in the same run (`--floor`), and on
Linux (`--linux`, CI's ubuntu in Docker) beside it in the background; opt-in, the concurrency-heavy tests under load
(PREPUSH_STRESS=N). --verify-only's repo-wide readers run alone. A runner from before a flag (the pushed tree's own,
read by grep) is called as it was then. Run as a light check (pre_push_checks.Processes), its lines the shell hook's."""
from __future__ import annotations

import re
from enum import Enum
from typing import List, Optional, Sequence

from processes import machine
from pre_push_hook.checks.pre_push_check import Check
from pre_push_hook.plan.pre_push_repo import into

RUNNER = "scripts/run-script-tests"
SHOWN = 80
PASSED = re.compile(r"^PASS|✓")
FAILED_ROW = re.compile(r"^\s*(?:FAIL|POLLUTE|STALLED|TIMEOUT)\s+\d+s\s+\S+")
FLOOR_FIX = "scripts/floor-bash --install"


def failure_lines(log: Sequence[str]) -> List[str]:
    """The log without its PASS rows, the first 80 lines, the table's failing rows (`FAIL 9s scripts/x-test.sh`, the shape
    agentctl's verdict names a failing self-test by) FIRST: a long failure block ahead of them cut them off, and the
    landing check said "scripttests (no failing test named)"."""
    lines = [line for line in log if not PASSED.search(line)]
    rows = [line for line in lines if FAILED_ROW.match(line)]
    return (rows + [line for line in lines if not FAILED_ROW.match(line)])[:SHOWN]


def shown_failures(c: Check, log: str) -> None:
    c.shown(failure_lines(c.log_text(log)))


def last_line(c: Check, log: str) -> str:
    lines = c.log_text(log)
    return lines[-1] if lines else ""


def supports(c: Check, flag: str) -> bool:
    """Whether the pushed tree's runner takes `flag` (`grep -q -e <flag> scripts/run-script-tests`)."""
    return flag in c.repo.files.read_text_or(RUNNER, "")


def skipped(c: Check, name: str) -> bool:
    return name in c.repo.env.get("PREPUSH_SKIP", "").split()


class FloorRun(Enum):
    """Whether the self-tests also run under the floor bash."""
    NOT_ASKED = "a pushed runner from before --bash"
    SKIPPED = "PREPUSH_SKIP=floor"
    ASKED = "the floor run is made"


def floor_run_asked(runner_has_bash: bool, floor_skipped: bool) -> FloorRun:
    if not runner_has_bash:
        return FloorRun.NOT_ASKED
    return FloorRun.SKIPPED if floor_skipped else FloorRun.ASKED


def floor_bash(c: Check) -> "tuple[bool, str]":
    """(found, path) of the floor bash 3.2 (scripts/floor-bash; PREPUSH_FLOOR_BASH names one); "" for no floor run
    (PREPUSH_SKIP=floor, or a pushed runner from before --bash). No floor bash BLOCKS, as any missing tool does:
    ci-runner's Linux landing checks, whose missing bash 3 once passed in silence, let ed160b94b land a construct 3.2
    cannot parse (Order independence #72)."""
    running = {FloorRun.NOT_ASKED: lambda: (True, ""), FloorRun.SKIPPED: lambda: floor_skipped(c),
               FloorRun.ASKED: lambda: asked_floor(c)}
    return running[floor_run_asked(supports(c, "--bash"), skipped(c, "floor"))]()


def floor_skipped(c: Check) -> "tuple[bool, str]":
    c.say.warn("scripttests under the floor bash 3.2 SKIPPED (PREPUSH_SKIP=floor)")
    return True, ""


def named_floor(c: Check) -> "tuple[str, str]":
    """(the floor bash named by PREPUSH_FLOOR_BASH or scripts/floor-bash, "") or ("", why scripts/floor-bash found none);
    /bin/bash for a pushed tree from before scripts/floor-bash."""
    floor = c.repo.env.get("PREPUSH_FLOOR_BASH", "")
    if floor or not c.holds("-x", "scripts/floor-bash"):
        return floor or "/bin/bash", ""
    return floor_reported(*c.both(["scripts/floor-bash"]))


def floor_reported(code: int, out: str, err: str) -> "tuple[str, str]":
    """What scripts/floor-bash said: (its path, "") or ("", the missing-floor reason)."""
    if code != 0:
        return "", f"bash 3.2 ({err.replace(chr(10), ' ')})"
    return out.strip() or "/bin/bash", ""


def asked_floor(c: Check) -> "tuple[bool, str]":
    floor, why = named_floor(c)
    if why:
        return c.missing("floor", why, FLOOR_FIX) == 0, ""
    return judged_floor(c, floor)


def judged_floor(c: Check, floor: str) -> "tuple[bool, str]":
    return floor_verdict(c, floor, floor_major(c, floor))


def floor_major(c: Check, floor: str) -> str:
    return bash_major(c, floor) if c.holds("-x", floor) else ""


def floor_verdict(c: Check, floor: str, major: str) -> "tuple[bool, str]":
    """(found, path): the floor when it is bash 3, else blocked, said."""
    if major == "3":
        return True, floor
    found = f"bash {major}" if major else "no bash"
    return c.missing("floor", f"bash 3.2 (the floor; {floor} is {found})",
                     "scripts/floor-bash --install, or PREPUSH_FLOOR_BASH=<a bash 3.2>") == 0, ""


# ── the leaves: each one effect, no decision ──
def background(c: Check, argv: Sequence[str], log: str) -> "machine.Process[bytes]":
    c.say.flush()
    return machine.spawn(into(log, argv), machine.Ran(c.repo.cwd, c.env_with(None)))


def passed(run: "machine.Process[bytes]") -> bool:
    return machine.waited(run, None) and run.returncode == 0


def system(c: Check) -> str:
    return c.repo.env.get("PREPUSH_UNAME") or machine.output(["uname", "-s"])[1].strip()


def bash_major(c: Check, bash: str) -> str:
    """The major version `bash` says, its stderr dropped; "" when it says none."""
    return machine.output([bash, "-c", 'echo "${BASH_VERSINFO[0]}"'], cwd=c.repo.cwd, env=c.repo.env)[1].strip()


def readers(c: Check) -> int:
    """--verify-only's repo-wide self-tests, alone."""
    log = c.tmp("scripttests.log")
    if c.logged([RUNNER, "--changed", c.text("base_sha"), "--readers"], log) == 0:
        c.printed([last_line(c, log)])
        return 0
    shown_failures(c, log)
    return 1


def native(c: Check, floor_args: List[str]) -> int:
    log = c.tmp("scripttests.log")
    if c.logged([RUNNER, "--changed", c.text("base_sha"), *floor_args], log) != 0:
        shown_failures(c, log)
        return 1
    c.printed([last_line(c, log)])
    if c.repo.env.get("PREPUSH_STRESS", "0") == "0":
        c.printed([line for line in c.log_text(log) if line.startswith("run-script-tests: concurrency-heavy")])
    if floor_args:
        floored = sum(1 for line in c.log_text(log) if line.endswith(" (floor)"))
        c.printed([f"under {floor_args[1]}: the floor's scope, in the same run ({floored} test(s))"])
    return 0


def linux(c: Check, run: "machine.Process[bytes]") -> int:
    return linux_said(c, passed(run))


def linux_said(c: Check, ran_clean: bool) -> int:
    log = c.tmp("scripttests-linux.log")
    if ran_clean:
        c.printed([f"on Linux: {last_line(c, log)}"])
        return 0
    if "--linux needs a running Docker" in c.repo.files.read_text_or(log, ""):
        c.printed(["on Linux: SKIPPED (Docker is not running -- start Rancher/Docker Desktop to run them as CI does)"])
        return 0
    c.shown(["on Linux (scripts/run-script-tests --linux; PREPUSH_SKIP=linux skips it):"])
    shown_failures(c, log)
    return 1


def stress(c: Check, times: str) -> int:
    log = c.tmp("scripttests-stress.log")
    if c.logged([RUNNER, "--changed", c.text("base_sha"), "--stress", times], log) == 0:
        said = ";".join(line for line in c.log_text(log) if re.search(r"^STRESS|no concurrency-heavy", line))
        c.printed([f"stressed (PREPUSH_STRESS={times}): {said}"])
        return 0
    c.shown([f"under stress (PREPUSH_STRESS={times}, scripts/run-script-tests --stress):"])
    shown_failures(c, log)
    return 1


def floor_apart(c: Check, run: "machine.Process[bytes]", floor: str) -> int:
    log = c.tmp("scripttests-floor.log")
    if passed(run):
        c.printed([f"under {floor}: {last_line(c, log)}"])
        return 0
    c.shown([f"under the floor bash {floor} (scripts/floor-bash; PREPUSH_SKIP=floor skips it):"])
    shown_failures(c, log)
    return 1


def scripttests(c: Check) -> int:
    """ONE RUN, ONE POOL (--floor): the floor's scope under 3.2 and the rest natively -- run side by side, a test in
    both ran twice at once, and the contention alone kept a hook change ~+43 s over the landing budget (2026-11-16).
    ALREADY ON LINUX (ci-runner's landing checks): the native run IS the Linux run, so the Docker copy is skipped,
    said."""
    if c.text("scripttests_readers"):
        return readers(c)
    return floored(c, floor_bash(c))


def floored(c: Check, floor_found: "tuple[bool, str]") -> int:
    found, floor = floor_found
    if not found:
        return 1
    return passes(c, floor)


def floor_arguments(c: Check, floor: str) -> List[str]:
    """The runner's own --floor when it has one; none for no floor or a runner from before it."""
    return ["--floor", floor] if floor and supports(c, "--floor)") else []


def apart_wanted(floor: str, floor_args: List[str]) -> bool:
    """A runner from before --floor gets its own floor run, beside the native one."""
    return bool(floor) and not floor_args


def apart_run(c: Check, floor: str, floor_args: List[str]) -> Optional["machine.Process[bytes]"]:
    if apart_wanted(floor, floor_args):
        return floor_run(c, floor)
    return None


def passes(c: Check, floor: str) -> int:
    floor_args = floor_arguments(c, floor)
    apart = apart_run(c, floor, floor_args)
    on_linux = linux_run(c)
    return finished(c, native(c, floor_args), on_linux, apart, floor)


def finished(c: Check, native_code: int, on_linux: Optional["machine.Process[bytes]"],
             apart: Optional["machine.Process[bytes]"], floor: str) -> int:
    """The native run's status with the Linux pass, the stress runs (only after a clean run) and the floor run beside it."""
    code = native_code | linux_awaited(c, on_linux)
    code |= stressed(c) if code == 0 else 0
    return code | floor_awaited(c, apart, floor)


def linux_awaited(c: Check, run: Optional["machine.Process[bytes]"]) -> int:
    return linux(c, run) if run is not None else 0


def floor_awaited(c: Check, run: Optional["machine.Process[bytes]"], floor: str) -> int:
    return floor_apart(c, run, floor) if run is not None else 0


def stressed(c: Check) -> int:
    """STRESS, opt-in (PREPUSH_STRESS=N): the concurrency-heavy tests the push selects, N runs of each at once."""
    times = c.repo.env.get("PREPUSH_STRESS", "0")
    return stress(c, times) if times != "0" and supports(c, "--stress)") else 0


def floor_run(c: Check, floor: str) -> "machine.Process[bytes]":
    """A runner from before --floor: its own floor run, beside the native one, as before."""
    return background(c, [RUNNER, "--changed", c.text("base_sha"), "--bash", floor], c.tmp("scripttests-floor.log"))


class LinuxPass(Enum):
    """What the Docker pass beside the native run is."""
    IS_NATIVE = "the host is Linux: the native run is Linux's"
    NONE = "skipped, or a runner from before --linux"
    DOCKER = "run-script-tests --linux in the background"


def linux_pass_kind(system_name: str, linux_skipped: bool, runner_has_linux: bool) -> LinuxPass:
    if system_name == "Linux":
        return LinuxPass.IS_NATIVE
    return LinuxPass.NONE if linux_skipped or not runner_has_linux else LinuxPass.DOCKER


def linux_run(c: Check) -> Optional["machine.Process[bytes]"]:
    """The Docker pass beside the native run; none on Linux (said: the native run is Linux's) or when skipped."""
    return linux_pass(c, system(c))


def native_is_linux(c: Check) -> None:
    c.printed(["on Linux: this run is Linux's (the Docker pass, run-script-tests --linux, would repeat it)"])


def docker_pass(c: Check) -> "machine.Process[bytes]":
    return background(c, [RUNNER, "--linux", "--changed", c.text("base_sha")], c.tmp("scripttests-linux.log"))


def linux_pass(c: Check, system_name: str) -> Optional["machine.Process[bytes]"]:
    passing = {LinuxPass.IS_NATIVE: lambda: native_is_linux(c), LinuxPass.NONE: lambda: None,
               LinuxPass.DOCKER: lambda: docker_pass(c)}
    return passing[linux_pass_kind(system_name, skipped(c, "linux"), supports(c, "--linux"))]()
