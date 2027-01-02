"""order_compare.py's records read back: every leg's verdict as markdown (`summary`), scala's reverse and shuffled legs
compared, and the run's one word with its JSON (`verdict`).

A leg with no record while others have one was NOT TESTED: GitHub gave its job no runner (agentctl's runnercapacity: nothing
was tested, rerun once, never a red), or its preflight or setup stopped it before its tests. It is named so, and it keeps the
run's word off `pass` (`untested`), so five green legs never read as a whole run tested."""
from __future__ import annotations

import os
import sys
from typing import Iterable, List, Optional, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from seams.tool_files import Files  # noqa: E402

NO_RECORD = "no record (the leg did not finish)"
SCALA = ("scala", "scala-walks")  # the scala suites' two halves, each run in both orders (order-independence.yml)
LEGS = (*(f"{half}-{order}" for half in SCALA for order in ("reverse", "shuffled")), "android", "android-instrumented", "swift", "ios")
NOT_TESTED = "untested"

# THE PUSH WORKFLOW RUNNING A LEG'S TESTS THE SAME WAY, in default order (the owner, 2026-12-31: "ignore failures that
# other runs' tests also catch"): a leg whose every failing test fails in default order too is that workflow's red, not
# this one's. android-instrumented has none: it runs each class ALONE (a fresh install each), its control pass too, and
# android.yml runs them together, so a class failing alone stays this workflow's red.
OWNERS = {**{leg: "Main (main.yml)" for leg in LEGS if leg.startswith("scala-")}, "android": "Android (android.yml)",
          "swift": "iOS (ios.yml unit-integration)", "ios": "iOS (ios.yml ui-tests)"}
# Tests a leg runs DEEPER than its owner: android's sync model at 20000 seeds (-PsyncModelSeeds; android.yml its push
# count). The swift leg's sync model at 2000 seeds is a step of its own, outside the leg: its failure is always red.
UNOWNED = {"android": ("pl.kinowo.StateSyncModelTest",)}


def regression_owner(leg: str, failed: List[str], default_order_failed: List[str]) -> Optional[str]:
    """PURE. The workflow owning the leg's red when EVERY test it failed fails in default order too and that workflow
    runs each of them the same way; None otherwise (a test passing in default order is an order candidate: this red)."""
    owner = OWNERS.get(leg)
    deeper = UNOWNED.get(leg, ())
    if not owner or not failed or set(failed) != set(default_order_failed):
        return None
    return None if any(t.startswith(deeper) for t in failed if deeper) else owner


def read(files: Files, path: str) -> str:
    """A record's text, its trailing newlines dropped (`$(cat f)`); "" when it is not there."""
    try:
        return files.read_text(path).rstrip("\n")
    except OSError:
        return ""


def lines_of(files: Files, path: str) -> List[str]:
    text = read(files, path)
    return text.split("\n") if text else []


def lines(items: Iterable[str]) -> str:
    """A line each, or nothing at all."""
    return "".join(f"{i}\n" for i in items)


def names(tests: Iterable[str]) -> str:
    return ", ".join(f"`{t}`" for t in tests)


def with_not_tested(legs: List[Tuple[str, str]]) -> List[Tuple[str, str]]:
    """The recorded (leg, verdict)s, then each leg with no record as not tested."""
    return legs + [(leg, NOT_TESTED) for leg in not_tested([leg for leg, _ in legs])]


def recorded(files: Files, directory: str) -> List[Tuple[str, str]]:
    """(leg, verdict) of every <leg>.verdict, in name order."""
    paths = sorted(os.path.join(directory, n) for n in files.list(directory, ".verdict")) if files.is_dir(directory) else []
    return [(os.path.basename(p)[:-len(".verdict")], read(files, p)) for p in paths if files.is_file(p)]


def not_tested(recorded_legs: List[str]) -> List[str]:
    """The legs with no record, in name order -- none when no leg recorded anything (the run reached no tests at all)."""
    return sorted(leg for leg in LEGS if leg not in recorded_legs) if recorded_legs else []


def leg_line(files: Files, directory: str, leg: str, verdict: str) -> str:
    if verdict == NOT_TESTED:
        return f"- `{leg}`: **not tested**: no record (no runner took its job, or its preflight or setup stopped it before its tests)"
    if verdict == "pass":
        return f"- `{leg}`: passed"
    if verdict == "regression":
        failing = names(lines_of(files, os.path.join(directory, f"{leg}.control.txt")))
        owner = read(files, os.path.join(directory, f"{leg}.owner.txt"))
        if owner:
            return f"- `{leg}`: regression, owned by {owner}: {failing} fail in default order too (not this workflow's red)"
        return f"- `{leg}`: **REGRESSION, not an order dependence**: {failing} fail in default order too"
    if verdict == "order":
        return f"- `{leg}`: **order dependence (or a flake)**: {names(lines_of(files, os.path.join(directory, f'{leg}.txt')))}" \
               " pass in default order"
    return f"- `{leg}`: no order verdict (it failed naming no test)"


def summary(files: Files, directory: str, seed: str) -> str:
    out = ["### Order verdict, every leg"]
    legs = with_not_tested(recorded(files, directory))
    out += [leg_line(files, directory, leg, verdict) for leg, verdict in legs] or [
        "- no leg recorded a verdict (none reached its tests: a preflight, its setup or the runner)"]
    return lines(out) + "".join(scala_compare(files, directory, half, seed) for half in SCALA)


class ScalaLegs:
    """One half of scala's suites, its two orders side by side: a suite failing in BOTH is a regression; one in one order alone a candidate."""

    def __init__(self, files: Files, directory: str, half: str) -> None:
        self.files = files
        self.half = half
        self.directory = directory
        for order in ("reverse", "shuffled"):
            if not files.is_file(self.path(order, "txt")):
                files.write_text(self.path(order, "txt"), "")
        self.failed = {order: lines_of(files, self.path(order, "txt")) for order in ("reverse", "shuffled")}

    def path(self, order: str, kind: str) -> str:
        return os.path.join(self.directory, f"{self.half}-{order}.{kind}")

    def result(self, order: str) -> str:
        return read(self.files, self.path(order, "result")) if self.files.is_file(self.path(order, "result")) else NO_RECORD

    def reached(self, order: str) -> bool:
        """A leg gives a verdict when it passed or named what failed; a suite failing in one order is compared only
        against a leg that did, never against one cut short (a compile error, a timeout) before reaching it."""
        return self.result(order) == "success" or self.files.size(self.path(order, "txt")) > 0

    def only(self, order: str, other: str) -> List[str]:
        return [s for s in self.failed[order] if s not in self.failed[other]]

    def one_order(self, order: str, other: str, seed: str) -> List[str]:
        suites = self.only(order, other)
        if not suites:
            return []
        if not self.reached(other):
            return [f"{names(suites)} failed in the {order} order; the {other} leg reached no verdict to compare it with"]
        replay = "reverse" if order == "reverse" else seed or "<seed>"
        return [f"**order dependence**: {names(suites)} fails only in the {order} order -- replay: "
                f"`TEST_ORDER_SEED={replay} sbt testUnitNoE2e`"]

    def findings(self, seed: str) -> List[str]:
        """The regression first, then each order's suites -- those the other leg reached no verdict to compare with
        before the order dependences -- then each leg that reached no verdict."""
        orders = ("reverse", "shuffled")
        out = self.in_both()
        uncompared = [o for o in orders if not self.reached(self.other(o))]
        for o in uncompared + [o for o in orders if o not in uncompared]:
            out += self.one_order(o, self.other(o), seed)
        out += [self.no_verdict(o) for o in orders if not self.reached(o)]
        return out or ["both orders passed"]

    def in_both(self) -> List[str]:
        both = [s for s in self.failed["reverse"] if s in self.failed["shuffled"]]
        return [f"**regression, not an order dependence: the same suite fails in both orders**: {names(both)}"] if both else []

    def no_verdict(self, order: str) -> str:
        return (f"**no order verdict** from the {order} leg: it ended {self.result(order)} naming no failing suite (a"
                " compile error, a timeout or the runner)")

    @staticmethod
    def other(order: str) -> str:
        return "shuffled" if order == "reverse" else "reverse"


def scala_compare(files: Files, directory: str, half: str, seed: str) -> str:
    return lines([f"### {half} suites, reverse vs shuffled"] + [f"- {f}" for f in ScalaLegs(files, directory, half).findings(seed)])


def next_word(verdict: str, word: str) -> str:
    """The run's word after one more leg: regression > order > none > untested > pass."""
    rank = ("regression", "order", "none", NOT_TESTED)
    if verdict in rank:
        return word if word in rank[:rank.index(verdict)] else verdict
    return word or "pass"


def verdict_json(readings: List[Tuple[str, str, List[str], List[str]]]) -> Tuple[str, str]:
    """(the run's word, order-verdict.json's text) of each leg's (name, verdict, failing tests, failing tests in default order)."""
    word = ""
    legs: List[str] = []
    for leg, verdict, failing, default_order in readings:
        word = next_word(verdict, word)
        failed = ",".join(f'"{t}"' for t in failing if t)
        control = ",".join(f'"{t}"' for t in default_order if t)
        legs.append(f'"{leg}":{{"verdict":"{verdict}","failed":[{failed}],"default_order_failed":[{control}]}}')
    word = word or "none"  # no leg recorded anything: no verdict
    return word, f'{{"verdict":"{word}","legs":{{{",".join(legs)}}}}}\n'


def run_verdict(files: Files, directory: str) -> str:
    readings = [(leg, verdict, lines_of(files, os.path.join(directory, f"{leg}.txt")),
                 lines_of(files, os.path.join(directory, f"{leg}.control.txt")))
                for leg, verdict in with_not_tested(recorded(files, directory))]
    word, text = verdict_json(readings)
    files.write_text(os.path.join(directory, "order-verdict.json"), text)
    return word
