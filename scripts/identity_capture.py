#!/usr/bin/env python3
"""Re-capture the unmatched-cluster fixture (test/resources/fixtures/identity-unmatched/<cc>.json.gz)
in one command — docs/design/identity-resolver.md §20.14 item 5.

  scripts/identity-capture.sh [--dry-run] [--capture|--fill] [--parallel 2] [--heap 12g] [cc...]

  cc...       countries to capture (default: us de uk pl es, run largest first)
  --capture   capture every country named, whatever its fixture's inputs
  --fill      fill every country named (its <cc>.json.gz must exist)
  --parallel  countries run side by side, one JVM each (default 2; fewer when memory holds fewer
              12g heaps beside 4 GB for the rest), sharing 4 live reads per host between them
  --heap      each country's JVM heap (default 12g)
  --dry-run   print the plan — what it would download, export and run, with every variable — and
              touch neither prod nor the network

CAPTURE OR FILL, per country, said and logged: a FILL (integration.UnmatchedClustersFill, minutes)
answers only the questions a change newly asks of the fixture's clusters; a CAPTURE resolves the
whole corpus again. It fills when <cc>.json.gz exists and its decisions are unchanged under the
current code — <cc>.inputs, stamped by each capture, names the same recording and the same hash of
the code deciding them (scripts.IdentityCapture.DecisionInputs) — and captures otherwise.

What a capture does (scripts.IdentityCapture, worker/src/test/scala/scripts, does the work):
  1. finds the newest successful "Record scrape fixtures" run (scripts/identity-tools's newest-recording, passed
     on as $KINOWO_IDENTITY_NEWEST_RECORDING) and fetches its corpora (artifact
     scrape-fixtures-<cc>) and the enrichment trees recorded with them (release convergence-fixtures,
     enrichment-<cc>-<run>.tar.*) into $KINOWO_IDENTITY_CAPTURE_WORK (default target/identity-capture),
     skipping a country whose download is already that run's;
  2. exports prod's identity_family_answers (kinowo, kinowo_<cc>) READ-ONLY over the prod tunnel
     (scripts/lib/mongo/prod_tunnel.py's `run`; the URI is the Touch ID vault's MONGODB_URI, unless
     exported, rewritten to the tunnel and never printed) — or over
     $KINOWO_IDENTITY_FAMILY_URI where the caller (CI) already holds a read-only route;
  3. runs each country's integration.UnmatchedClustersCapture in a JVM of its own, against the
     it/ Mongo (127.0.0.1:28017) in a database of its own, every directory defaulted (a variable you
     set is kept), the TMDB key read from the Touch ID vault (TMDB_API_KEY) unless
     KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY is set — both secrets in ONE `secrets run` (one Touch ID):
     the tool re-runs itself under it before compiling, naming only the keys still missing; a country whose capture
     read venue pages live ("capture again") is captured again to answer them, while each capture reads more (at most
     4 captures);
  4. prints each phase's time and throughput, and exits non-zero, naming them, when any country's JVM
     failed, was killed or printed no capture.

Then judge every new take into identity-judgements.tsv and re-baseline expected-matches.tsv (the ratchet,
worker/src/test/scala/services/identity/UnmatchedClustersRatchetSpec.scala)."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass, field
from typing import Dict, List, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
from processes import machine  # noqa: E402
import tool_process  # noqa: E402
from processes import tool_shell  # noqa: E402
from mongo import prod_tunnel  # noqa: E402
import vault_env  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

TAG = "[identity-capture]"
FAMILY = "KINOWO_IDENTITY_FAMILY_URI"
PROD = "KINOWO_PROD_MONGODB_URI"
NEWEST = "KINOWO_IDENTITY_NEWEST_RECORDING"
TMDB_SPEC = "KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY=TMDB_API_KEY"
# Under its own name, NOT MONGODB_URI: the capture JVMs inherit this environment, and a MONGODB_URI there replaces
# each one's local throwaway database (IdentityCapture.environment).
PROD_SPEC = f"{PROD}=MONGODB_URI"
CAPTURE_CLASSES = re.compile(r"/worker/target/[^/]+/test-classes$")


def capture_class_file(classpath: str) -> str:
    """The IdentityCapture class file under the first test-classes entry of `classpath`; empty (no file) when it has none."""
    classes = [entry for entry in classpath.split(":") if CAPTURE_CLASSES.search(entry)]
    return os.path.join(classes[0], "scripts", "IdentityCapture.class") if classes else ""


@dataclass
class Options:
    dry: bool = False
    fill: bool = False
    help: bool = False
    java: List[str] = field(default_factory=lambda: [])


def options(argv: List[str]) -> Options:
    """Every argument is the JVM's, as given (a --heap / --parallel value too); the tool reads its own few."""
    o = Options(java=list(argv))
    o.dry = "--dry-run" in argv
    o.fill = "--fill" in argv
    o.help = any(arg in ("-h", "--help") for arg in argv if arg not in values_of(argv))
    return o


def values_of(argv: List[str]) -> List[str]:
    return [argv[i + 1] for i, arg in enumerate(argv[:-1]) if arg in ("--heap", "--parallel")]


class Capture:
    def __init__(self, o: Options, env: Dict[str, str], runner: tool_process.Runner, files: Files) -> None:
        self.o, self.env, self.runner = o, env, runner
        self.files = files
        self.reads_prod = not o.dry and not o.fill and not env.get(FAMILY) and not env.get("KINOWO_IDENTITY_FAMILY_SEED")
        self.work = ""

    def needed_secrets(self) -> List[str]:
        """The vault specs this run needs: none for a dry run, the prod one only where the family export reads prod."""
        if self.o.dry:
            return []
        return [TMDB_SPEC, *([PROD_SPEC] if self.reads_prod else [])]

    def secrets(self, argv: List[str]) -> bool:
        """The secrets, up front and together, so a missing one costs one Touch ID before the compile rather than a
        failure after it; this tool run again under `secrets run` when one is missing (it does not return then)."""
        needed = self.needed_secrets()
        if vault_env.exec_under_vault(needed, [sys.executable, os.path.abspath(__file__), *argv]):
            return True
        print(f"[vault] {vault_env.not_set_message(vault_env.missing_specs(needed))}", file=sys.stderr)
        return False

    def newest(self) -> None:
        """The newest recording, found by the shared helper and handed to scripts.IdentityCapture. A lookup that fails
        leaves it unset: the JVM keeps the downloads it has and fails a country with none."""
        if self.o.dry:
            return
        self.record_newest(tool_shell.identity_capture(self.runner, self.env, "identity-capture", "newest-recording", []))

    def record_newest(self, done: tool_process.Captured) -> None:
        if done.code == 0:
            self.env[NEWEST] = done.stdout.strip()
        else:
            self.env.pop(NEWEST, None)
            print(f"{TAG} the newest recording could not be looked up (above)", file=sys.stderr)

    def classpath(self) -> Optional[str]:
        """The integration classpath, compiled once: every country's JVM runs on it. sbt's whole output goes to a log,
        and only a line that IS a classpath is kept (2026-10-12: `java -cp` handed whatever sbt printed last)."""
        print(f"{TAG} compiling the integration classpath", flush=True)
        log = os.path.join(self.work, "sbt.log")
        compiled = self.runner.run(tool_process.Command(
            ["sbt", "-batch", "worker/IntegrationTest/compile", "export worker/IntegrationTest/fullClasspath"],
            self.env, log=log))
        if compiled != 0:
            return self.failed(log, "sbt failed to compile the integration classpath (log above)")
        line = tool_shell.identity_capture(self.runner, self.env, "identity-capture", "classpath-line", [log]).stdout.strip()
        self.files.write_text(os.path.join(self.work, "classpath"), line + "\n" if line else "")
        if not self.files.is_file(capture_class_file(line)):
            return self.failed(log, "no classpath holding scripts.IdentityCapture in sbt's output (log above)")
        return line

    def failed(self, log: str, why: str) -> None:
        sys.stderr.write(self.files.read_text(log, errors="replace"))
        print(f"{TAG} {why}", file=sys.stderr)

    def capture(self, classpath: str) -> int:
        """The capture JVM; prod reached by it only as the family export's route, through a tunnel of this run's."""
        java = ["java", "-Xmx2g", "-Djava.awt.headless=true", "-cp", classpath, "scripts.IdentityCapture", *self.o.java]
        if not self.reads_prod:
            return self.runner.run(tool_process.Command(java, self.env))
        uri = self.env.pop(PROD)
        argv, env = prod_tunnel.run_command(sys.executable, "identity-capture", FAMILY, uri, java, self.env)
        return self.runner.run(tool_process.Command(argv, env))

    def main(self, argv: List[str]) -> int:
        if not self.secrets(argv):
            return 2
        return self.compiled_and_captured()

    def compiled_and_captured(self) -> int:
        """The work directory made, the newest recording looked up, the classpath compiled, then the capture JVM run."""
        self.make_work_directory()
        self.newest()
        classpath = self.classpath()
        return 1 if classpath is None else self.capture(classpath)

    def make_work_directory(self) -> None:
        """KINOWO_IDENTITY_CAPTURE_WORK, else target/identity-capture, made."""
        self.work = self.files.path(self.env.get("KINOWO_IDENTITY_CAPTURE_WORK") or "target/identity-capture")
        self.files.make_directories(self.work)


def main(argv: List[str], files: Files) -> int:
    o = options(argv)
    if o.help:
        print(__doc__)
        return 0
    env, runner = dict(machine.environment()), tool_process.SubprocessRunner()
    machine.enter(ROOT)
    return Capture(o, env, runner, files).main(argv)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files(LocalDisk(), ROOT)))
