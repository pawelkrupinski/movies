#!/usr/bin/env python3
"""THE IDENTITY BOOT-COST CHECK: what the identity model allocates and spends a family -- a cold resolve, the worker's
take-up re-resolving every family after a rules change, and a take-up with nothing moved -- over the pinned identity
slices (scripts.IdentityBootCost, worker's test tree), held to test/resources/identity-boot-cost-baseline.tsv
(scripts/identity_boot_cost.py). Run it on any change to the resolver's hot paths or the boot re-resolve, BEFORE
landing: on 2026-11-20 ~17-20 MB a family of boot allocation was found only after deploy, in production's GC.

  scripts/identity-boot-cost [--update] [--runs N] [--out DIR]

The measure runs in a JVM of its own on worker's test classpath (from this checkout's kept sbt server), without
escape analysis (`-XX:-DoEscapeAnalysis`: the bytes are the code's, not the JIT's state's) and with the worker's
boxed-integer cache (`-XX:AutoBoxCacheMax=16384`, infra/jvm/worker.options), under one governor ticket
(scripts/gov-run --job identity-boot-cost). Not part of testUnit or the pre-push hook: ~2-4 minutes, on demand.

  --update    record the measure as the baseline (its tolerance row kept): after a deliberate change, with the
              figures in the commit message
  --runs N    measured passes a phase, the median kept (default 3)
  --out DIR   keep rows.tsv, the sbt and JVM logs in DIR (default: a temporary directory)

Exit 0 within the baseline (or updated); 1 a phase's bytes a family rose past the tolerance; 2 the measure failed."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import List, Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from processes import tool_python  # noqa: E402

TOOL = "identity-boot-cost"
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
PURPOSE = "The identity boot-cost check: what the identity model allocates and spends a family"
JVM_FLAGS = ("-XX:-DoEscapeAnalysis", "-XX:AutoBoxCacheMax=16384", "-Xmx2g", "-Djava.awt.headless=true",
             "-Duser.language=en", "-Duser.country=US")


class NoVerdict(Exception):
    """The measure failed: its line said after the tool's name, the exit 2."""


@dataclass
class Options:
    update: bool = False
    runs: str = "3"
    out: str = ""


def usage() -> str:
    """The header as the shell tool's usage_from_header printed it: its Purpose line first."""
    return f"Purpose: {PURPOSE}\n{__doc__}\n"


def word(o: Options, argv: List[str], i: int) -> int:
    if argv[i] == "--update":
        o.update = True
        return i
    if argv[i] in ("--runs", "--out"):
        setattr(o, argv[i][2:], tool_cli.value_at(argv, i))
        return i + 1
    raise tool_cli.UsageError(f"unknown argument {argv[i]}")


def parsed(argv: List[str]) -> Optional[Options]:
    o = tool_cli.read_options(Options(), argv, usage(), word)
    if o is not None and (not re.fullmatch(r"[0-9]+", o.runs) or o.runs == "0"):
        raise tool_cli.UsageError(f"--runs wants a whole number above 0, not '{o.runs}'")
    return o


def tail(files: Files, path: str, lines: int) -> str:
    """`tail -n <lines>`: the file's last lines, as they end."""
    return "".join(files.read_text(path, errors="replace").splitlines(keepends=True)[-lines:])


def setting(env: Mapping[str, str], name: str, default: str) -> str:
    """The environment's KINOWO_BOOT_COST_<name>, else the default."""
    return env.get(f"KINOWO_BOOT_COST_{name}") or default


def sbt_of(env: Mapping[str, str]) -> str:
    """KINOWO_BOOT_COST_SBT, else this checkout's sbt-warm."""
    return setting(env, "SBT", os.path.join(ROOT, "scripts", "sbt-warm"))


def last_path_line(log: str) -> str:
    """The last line of sbt's `export` output (a path, so starting with /); empty when it printed none."""
    paths = [line for line in log.splitlines() if line.startswith("/")]
    return paths[-1] if paths else ""


class BootCost:
    def __init__(self, env: Mapping[str, str], runner: tool_process.Runner, files: Files, out: str) -> None:
        self.env, self.runner, self.files, self.out = env, runner, files, out

    def logged(self, argv: List[str], log: str, failed: str) -> None:
        """`argv` from the checkout, its output in `log`; NoVerdict, the log's tail shown, when it failed."""
        path = os.path.join(self.out, log)
        if self.runner.run(tool_process.Command(argv, self.env, log=path, cwd=ROOT)) != 0:
            sys.stderr.write(tail(self.files, path, 30))
            raise NoVerdict(f"{failed} (log: {path})")

    def classpath(self) -> str:
        """worker's test classpath, compiled and exported by the checkout's sbt."""
        self.logged([sbt_of(self.env), "worker/Test/compile", "export worker/Test/fullClasspath"], "sbt.log",
                    "sbt worker/Test/compile failed")
        log = self.files.read_text(os.path.join(self.out, "sbt.log"), errors="replace")
        exported = last_path_line(log)
        if not exported:
            raise NoVerdict(f"no classpath in sbt's export (log: {self.out}/sbt.log)")
        return exported

    def measure(self, o: Options) -> int:
        """The rows measured in a JVM of their own, under one governor ticket, then held to the baseline."""
        java = setting(self.env, "JAVA", "java")
        rows = os.path.join(self.out, "rows.tsv")
        self.logged([os.path.join(ROOT, "scripts", "gov-run"), "--job", TOOL, "--cores", "1", "--mem", "3", "--",
                     java, *JVM_FLAGS, "-cp", self.classpath(), "scripts.IdentityBootCost", rows, o.runs], "jvm.log",
                    "the measure failed")
        sys.stdout.write(tail(self.files, os.path.join(self.out, "jvm.log"), 1))
        sys.stdout.flush()
        return self.held_to_baseline(rows, o.update)

    def held_to_baseline(self, rows: str, update: bool) -> int:
        """The measured rows checked against the baseline, or recorded as the new one."""
        baseline = setting(self.env, "BASELINE",
                           os.path.join(ROOT, "test", "resources", "identity-boot-cost-baseline.tsv"))
        ratchet = tool_python.isolated(os.path.join(HERE, "identity_boot_cost.py"), "update" if update else "check",
                                       "--current", rows, "--baseline", baseline)
        return self.runner.run(tool_process.Command(ratchet, self.env, cwd=ROOT))


def own_checkout(runner: tool_process.Runner, env: Mapping[str, str]) -> bool:
    """It measures its own checkout, never another one's (scripts/own-checkout, which says which copy to run)."""
    guard = [os.path.join(HERE, "own-checkout"), os.path.join(HERE, TOOL)]
    return runner.run(tool_process.Command(guard, env)) == 0


def checked(o: Options, env: Mapping[str, str], runner: tool_process.Runner, files: Files) -> int:
    try:
        if o.out:
            files.make_directories(o.out)
            return BootCost(env, runner, files, os.path.abspath(o.out)).measure(o)
        with files.scratch("boot-cost-") as out:  # removed when the measure ends, whatever it said
            return BootCost(env, runner, files, out).measure(o)
    except NoVerdict as e:
        print(f"{TOOL}: {e}", file=sys.stderr)
        return 2


def main(argv: List[str], env: Mapping[str, str], files: Files) -> int:
    runner = tool_process.SubprocessRunner()
    if not own_checkout(runner, env):
        return 2
    code, o = tool_cli.parse_call(TOOL, "", lambda: parsed(argv))
    return checked(o, env, runner, files) if o is not None else code or 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), Files.here()))
