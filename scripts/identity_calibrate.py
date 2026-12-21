#!/usr/bin/env python3
"""Regenerate the identity resolver's calibrated evidence model from data (docs/design/identity-resolver.md §14).


  identity/src/main/resources/identity-decorations.json     the learned venue decorations, with provenance (learned
                                                           first: the title shapes the weights are fitted on read them)
  identity/src/main/resources/identity-weights.json         weights, calibration map, thresholds, cannot-link rules
  test/resources/fixtures/identity/identity-labels.json.gz  the labelled set, with its train/calibration/test split
  $REPORT/calibration-report.{md,json}, contradicted-prod-resolutions.tsv, prod-cross-check-mismatches.tsv

Usage:
  CORPORA=… FIXTURES=… PROD=… [REPORT=…] [EPSILON=certified|<rate>] [CASES=<jsonl>] [WEIGHTS=… LABELS=…]
    scripts/identity-calibrate.sh [--extract-prod]
  … scripts/identity-calibrate.sh --refit | --unified | --takes | --decorations-only | --refit-signal <signal>

Inputs:
  CORPORA   dir holding cinema-scrapes-<cc>.json.gz (the recorder's full corpora, run 36153174348)
  FIXTURES  dir holding enrichment-<cc>/ (the matching recorded enrichment trees, real directories)
  PROD      dir of the production snapshot (prod-<db>.jsonl). With --extract-prod the snapshot is (re)read from
            production first: READ-ONLY find() over movies + movie_slots of every country database
            (scripts/identity-calibrate/extract-prod.js, by identity_calibrate_extract.py), through the local prod
            tunnel (scripts/local-mirror/scripts/lib/mongo/prod_tunnel.py's `run`) with MONGODB_URI -- exported, else the
            Touch ID vault's (the tool re-runs itself under `secrets run movies MONGODB_URI`), rewritten to the tunnel.
            Without PROD no listing has a proposal to corroborate, so nothing is labelled.
  CASES     {"listingKey","tmdbId","name"} lines whose probabilities the report shows under both the naive-Bayes and
            the joint model (evaluation only). WEIGHTS/LABELS redirect the two artefacts. COUNTRIES narrows.
  VERSION   names the artefact (default calibration-<TODAY>, decorations-<TODAY> for --decorations-only); TODAY
            (YYYY-MM-DD, default today in UTC) is the clock, injectable for the test.

The report formats numbers in the JVM locale: every sbt runs in en-US ("0.97", not "0,97"; scripts/lib/identity_tooling/ci/identity_jvm.py).

--refit re-tunes the shipped identity-weights.json on the unmatched-cluster ratchet (no CORPORA, FIXTURES or PROD: the
checked-in captures and identity-judgements.tsv) -- the weekly identity-refit.yml job's measure, run by hand
(scripts/identity-refit --skip-checks; scripts/identity-refit runs its checks too; §14.10). RELEARN=<signal,…> refits
those signals from the fresh units alone.

--unified re-emits the unified evidence model's rows (§20: integration.IdentityUnifiedDataset over the recorded corpora,
the unmatched-cluster fixture and its labels, offline -- FAMILY_SEED and POSTER_CACHE optional, MONGODB_URI a
throwaway) into test/resources/fixtures/identity-unified/training.tsv.gz (and takes.tsv.gz), then refits
identity-unified-weights.json from them (scripts.IdentityUnifiedFit), its report in $REPORT/unified-report.md.
--takes re-emits the same way but checks in only the takes (takes.tsv.gz, the rows today's stack takes, which
MatchedTakesLabelSpec grades): the training rows, and the weights and rules fitted from them, stay as they are.

--decorations-only relearns identity-decorations.json alone (CORPORA and FIXTURES only; PROD is not read) without
refitting the weights (scripts.IdentityDecorationsLearn).

--refit-signal <listing-film signal> refits that one table, and the cannot-links reading it, in the shipped artefact
(scripts.IdentityCalibrate.refitSignal): every other weight, rule, the calibration map and the cut stay.

Exit: sbt's (or identity-refit's) status; 1 when an input is missing, MONGODB_URI cannot be had or prod does not answer.
Tested by scripts/identity_calibrate_test.py against a fake sbt, ssh, mongosh and vault and a stand-in identity-refit."""
from __future__ import annotations

import datetime
import os
import sys
from typing import Callable, Dict, List, Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
from processes import machine  # noqa: E402
import identity_calibrate_extract  # noqa: E402
from identity_tooling.ci import identity_jvm  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from processes import tool_python  # noqa: E402
from mongo import prod_tunnel  # noqa: E402

ROOT = os.path.dirname(HERE)
import vault_env  # noqa: E402

TAG = "identity-calibrate"
DEFAULT_REPORT = "target/identity-calibration"
UNIFIED = "test/resources/fixtures/identity-unified"
NEEDS = {"CORPORA": "set CORPORA to the dir of cinema-scrapes-<cc>.json.gz",
         "FIXTURES": "set FIXTURES to the dir of enrichment-<cc>/ trees",
         "PROD": "set PROD to the dir of the production snapshot (prod-<db>.jsonl)"}


class Missing(Exception):
    """An input the mode needs is not given: the tool stops, naming it."""


def unified_environment(env: Mapping[str, str], countries: str, corpora: str, fixtures: str) -> Dict[str, str]:
    """The unified dataset's sbt environment: the run's own, the countries and directories, the seed and poster cache if set."""
    merged = {**env, "KINOWO_IDENTITY_FULL": countries, "KINOWO_IDENTITY_CORPUS_DIR": corpora, "KINOWO_FIXTURE_ROOT": fixtures}
    for name in ("FAMILY_SEED", "POSTER_CACHE"):
        if env.get(name):
            merged[f"KINOWO_IDENTITY_{name}"] = env[name]
    return merged


class Calibration:
    def __init__(self, env: Dict[str, str], runner: tool_process.Runner, today: str, files: Files) -> None:
        self.env, self.runner, self.today, self.files = env, runner, today, files  # `files`: based at the checkout

    def run(self, argv: Sequence[str], env: Dict[str, str]) -> int:
        """One command, in the checkout (its relative paths -- scripts/, target/ -- are the checkout's)."""
        return self.runner.run(tool_process.Command(argv, env, cwd=ROOT))

    def value(self, name: str, default: str = "") -> str:
        return self.env.get(name) or default

    def need(self, name: str) -> str:
        if not self.env.get(name):
            raise Missing(f"{name}: {NEEDS[name]}")
        return self.env[name]

    def flag(self, flag: str, name: str) -> List[str]:
        """`--flag $NAME` when NAME is set (the shell's ${NAME:+--flag $NAME})."""
        return [flag, self.env[name]] if self.env.get(name) else []

    def sbt(self, heap: str, words: Sequence[str], env: Dict[str, str]) -> int:
        """One batch sbt, en-US, its command the words as one argument."""
        argv = [*identity_jvm.SBT, f"-J-Xmx{heap}", "-batch", " ".join(words)]
        return self.run(argv, env)

    def refit(self) -> int:
        report = self.value("REPORT", DEFAULT_REPORT)
        argv = ["scripts/identity-refit", "--skip-checks", "--report", f"{report}/refit-report.md",
                *self.flag("--relearn", "RELEARN")]
        return self.run(argv, self.env)

    def unified(self, corpora: str, fixtures: str, takes_only: bool) -> int:
        """The unified rows re-emitted, the takes checked in, and (not for --takes) the rows and their refit."""
        report = self.value("REPORT", DEFAULT_REPORT)
        out = f"{report}/unified"
        self.files.make_directories(out)
        env = unified_environment(self.env, self.value("COUNTRIES", "pl,uk,de,es,us"), corpora, fixtures)
        emitted = self.sbt("12g", ["worker/IntegrationTest/runMain integration.IdentityUnifiedDataset", "--out", out], env)
        if emitted != 0:
            return emitted
        self.check_in(out, "takes")
        return self.fitted(out, report, takes_only)

    def fitted(self, out: str, report: str, takes_only: bool) -> int:
        """The rows checked in and refitted, unless only the takes were asked (--takes)."""
        if takes_only:
            return 0
        self.check_in(out, "training")
        return self.sbt("8g", ["worker/Test/runMain scripts.IdentityUnifiedFit", "--report", f"{report}/unified-report.md"],
                        self.env)

    def check_in(self, out: str, name: str) -> None:
        """The emitted `<name>.tsv.gz` copied whole over the checked-in one."""
        self.files.write_bytes(f"{UNIFIED}/{name}.tsv.gz", self.files.read_bytes(f"{out}/{name}.tsv.gz"))

    def decorations(self, corpora: str, fixtures: str) -> int:
        version = self.value("VERSION", f"decorations-{self.today}")
        return self.sbt("12g", ["worker/Test/runMain scripts.IdentityDecorationsLearn", "--corpora", corpora,
                                "--fixtures", fixtures, "--version", version], self.env)

    def refit_signal(self, signal: Sequence[str], inputs: List[str]) -> int:
        if not signal:
            print(f"{TAG}: --refit-signal needs the listing-film signal to refit", file=sys.stderr)
            return 1
        return self.sbt("12g", ["worker/Test/runMain scripts.IdentityCalibrate", "--refit-signal", signal[0], *inputs,
                                *self.flag("--countries", "COUNTRIES"), *self.flag("--weights", "WEIGHTS")], self.env)

    def extract_prod(self, argv: Sequence[str], prod: str) -> int:
        """Production's snapshot read again, READ-ONLY, through a prod tunnel held for the reads' length."""
        rerun = tool_python.isolated(os.path.abspath(__file__), *argv, python=sys.executable)
        if not vault_env.exec_under_vault(["MONGODB_URI"], rerun):
            print("[vault] MONGODB_URI not set, and no `secrets` CLI on PATH to read it from the vault", file=sys.stderr)
            return 1
        reads = tool_python.isolated(identity_calibrate_extract.__file__, prod, python=sys.executable)
        argv, env = prod_tunnel.run_command(sys.executable, TAG, identity_calibrate_extract.URI, self.env["MONGODB_URI"],
                                            reads, self.env)
        return self.run(argv, env)

    def calibrate(self, inputs: List[str]) -> int:
        return self.sbt("12g", ["worker/Test/runMain scripts.IdentityCalibrate", *inputs,
                                "--report", self.value("REPORT", DEFAULT_REPORT),
                                "--epsilon", self.value("EPSILON", "certified"),
                                "--version", self.value("VERSION", f"calibration-{self.today}"),
                                *self.flag("--countries", "COUNTRIES"), *self.flag("--cases", "CASES"),
                                *self.flag("--weights", "WEIGHTS"), *self.flag("--labels", "LABELS")], self.env)

    def inputs(self) -> List[str]:
        """The corpora, fixtures and prod-snapshot directories the calibration reads, each named when missing."""
        return ["--corpora", self.need("CORPORA"), "--fixtures", self.need("FIXTURES"), "--prod", self.need("PROD")]

    def unified_mode(self, takes_only: bool) -> int:
        return self.unified(self.need("CORPORA"), self.need("FIXTURES"), takes_only)

    def refit_signal_mode(self, argv: List[str]) -> int:
        return self.refit_signal(argv[1:2], self.inputs())

    def extract_prod_mode(self, argv: List[str]) -> int:
        """The prod snapshot re-read (its inputs checked first, as the calibration's are), then the calibration over it."""
        inputs = self.inputs()
        extracted = self.extract_prod(argv, inputs[-1])
        return extracted if extracted != 0 else self.calibrate(inputs)

    def modes(self) -> Dict[str, Callable[[List[str]], int]]:
        """Each mode's flag and what it runs; no flag (or an unknown one) is the calibration itself."""
        return {"--refit": lambda argv: self.refit(),
                "--unified": lambda argv: self.unified_mode(False),
                "--takes": lambda argv: self.unified_mode(True),
                "--decorations-only": lambda argv: self.decorations(self.need("CORPORA"), self.need("FIXTURES")),
                "--refit-signal": self.refit_signal_mode,
                "--extract-prod": self.extract_prod_mode}

    def main(self, argv: List[str]) -> int:
        return self.modes().get(argv[0] if argv else "", lambda argv: self.calibrate(self.inputs()))(argv)


def main(argv: List[str], env: Dict[str, str], now: datetime.datetime, files: Files) -> int:
    """`now`: the clock, read once at the root; the day the versions are named by, unless $TODAY says otherwise.
    `files`: the disk, based at the checkout, where every relative path of the run is."""
    if argv[:1] in (["-h"], ["--help"]):
        print(__doc__)
        return 0
    today = env.get("TODAY") or now.strftime("%Y-%m-%d")
    try:
        return Calibration(env, tool_process.SubprocessRunner(), today, files).main(argv)
    except Missing as missing:
        print(f"{TAG}: {missing}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment()), datetime.datetime.fromtimestamp(machine.wall(), datetime.timezone.utc),
                  Files(LocalDisk(), ROOT)))
