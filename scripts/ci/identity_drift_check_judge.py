"""THE DRIFT CHECK'S JUDGEMENT (identity_drift_check.py): THE SCENARIO GUARD (head and base met the same scenario on each
seed, scripts/ci/drift_scenario.py, or no flip is judged: a HARNESS ERROR), THE DIFFERENTIAL (scripts/ci/drift_diff.py:
only a flip the head shows and its base does not fails), the verdict line, the red's seed and one-line reproducer, and
the step summary."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass, field
from functools import partial
from typing import List, Mapping, Optional, Tuple

from cli import tool_actions
import tool_process
from seams.tool_files import Files


@dataclass
class Differential:
    new: int = 0
    pre: int = 0
    removed: int = 0
    red: List[str] = field(default_factory=lambda: [])
    calm: List[str] = field(default_factory=lambda: [])


    def add(self, seed: str, new: int, pre: int, removed: int) -> None:
        self.new, self.pre, self.removed = self.new + new, self.pre + pre, self.removed + removed
        (self.red if new > 0 else self.calm).append(seed)

    def seed_lines(self) -> str:
        return "".join(s + "\n" for s in self.red + self.calm if s)

    def backlog_notice(self, seed_said: str) -> Optional[str]:
        if self.pre <= 0:
            return None
        return (f"{self.pre} pre-existing (backlog) flip(s) on seed(s) {seed_said} -- in the base too, "
                "not failed (identity-flip-backlog.tsv; the explorer files new ones)")


def judged_seeds(red: List[str], seed_said: str) -> str:
    """The seeds a red names, else every seed judged."""
    return " ".join(red) or seed_said


def is_red(open_divergences: int, in_between: int, new_flips: int) -> bool:
    """Whether the judgement is red: a divergence, a value served in between, or a flip the change adds."""
    return open_divergences + in_between + new_flips > 0


def diff_lines(log: str) -> Tuple[str, str]:
    """(the differential's lines but the last, as written to diff.txt; the last line, its counts summary)."""
    lines = log.rstrip("\n").split("\n")
    return "".join(line + "\n" for line in lines[:-1]), lines[-1]


def differing(seed: str, code: int) -> List[str]:
    """The seed, when its scenarios differ (status 1)."""
    return [seed] if code == 1 else []


def unreadable_code(code: int) -> bool:
    """Whether a scenario comparison's status says the scenarios could not be read (not 0 same, not 1 different)."""
    return code not in (0, 1)


def scenario_lines(text: str) -> str:
    """The `scenario: ` lines of the comparer's report, as printed."""
    return "".join(line + "\n" for line in text.split("\n") if line.startswith("scenario: "))


def diff_side(how: str, base: str, base_flips: str) -> Tuple[List[str], str]:
    """drift_diff.py's base argument and the line saying what the base is."""
    if how == "same-code":
        return ["--same-code"], f"base {base[:12]} (the same identity code: nothing replayed twice)"
    return ["--base", base_flips], f"base {base[:12]} ({how})"


def diff_counts(summary: str) -> Tuple[int, int, int]:
    """(new, pre-existing, removed) of drift_diff.py's last line."""
    n, p, r = (int(re.sub(rf".*{k}=([0-9]+).*", r"\1", summary)) for k in ("new", "pre-existing", "removed"))
    return n, p, r


def reproduction(cc: str, root: str, seeds: str, slices_stdout: str) -> str:
    """The one-line reproducer: the seeds, then each red slice (a line of drift_seeds.py slices) relative to the checkout."""
    slice_paths = [line for line in slices_stdout.split("\n") if line]
    repro = f"IdentityDrift {cc} --seed {seeds}"
    for slice_path in slice_paths:
        relative = slice_path[len(root) + 1:] if slice_path.startswith(root + "/") else slice_path
        repro += f"; slice: IdentityDrift {cc} --slice {relative} --seed {seeds}"
    return repro


class Judge:
    def __init__(self, root: str, cc: str, out: str, env: Mapping[str, str], runner: tool_process.Runner,
                 actions: tool_actions.Actions, files: Files) -> None:
        self.files = files
        self.root = root
        self.cc = cc
        self.out = out
        self.env = env
        self.runner = runner
        self.actions = actions
        self.fixtures = os.path.join(root, "test/resources/fixtures")

    def path(self, *parts: str) -> str:
        return os.path.join(self.out, *parts)

    def how(self, seed: str) -> str:
        return self.files.read_text(self.path("base", f"how-{seed}.txt"), errors="replace").strip()

    def python(self, script: str, args: List[str], log: str, append: bool = False) -> int:
        command = ["python3", os.path.join(self.root, "scripts/ci", script), *args]
        return self.runner.run(tool_process.Command(command, self.env, log=log, append=append))

    def verdict(self, said: str) -> None:
        self.files.write_text(self.path("verdict.txt"), said + "\n")

    def no_verdict(self, said: str) -> int:
        print(said, flush=True)
        self.verdict(said)
        return 2

    # ── the scenario guard ──────────────────────────────────────────────────────────────────

    def scenarios(self, seeds: List[str], seed_said: str) -> int:
        """0 when every seed's head and base met one scenario; 2 (said) otherwise."""
        report = self.path("scenario.txt")
        self.files.write_text(report, "")
        harness: List[str] = []
        unreadable = next(filter(partial(self.unreadable_scenario, report, harness), seeds), None)
        if unreadable is not None:
            sys.stdout.write(self.files.read_text(report, errors="replace"))
            return self.no_verdict(f"identity drift ({self.cc}): the scenarios of seed {unreadable} could not be read")
        return self.scenario_verdict(report, harness)

    def unreadable_scenario(self, report: str, harness: List[str], seed: str) -> bool:
        """Compare one seed's scenarios (appending the seed to `harness` when they differ); whether they could not be read."""
        code = self.scenario_code(report, seed)
        harness.extend(differing(seed, code))
        return unreadable_code(code)

    def scenario_code(self, report: str, seed: str) -> int:
        """drift_scenario.py's status comparing the seed's head and base scenarios: 0 the same, 1 different, else unreadable."""
        if self.how(seed) == "same-code":
            self.files.append_text(
                report, f"scenario: the base's identity code and harness are the head's on seed {seed} -- the same scenario\n")
            return 0
        return self.python("drift_scenario.py", ["compare", "--seed", seed, "--head", self.path(f"scenario-{self.cc}.tsv"),
                                                 "--base", self.path("base", f"scenario-{seed}.tsv")], report, append=True)

    def scenario_verdict(self, report: str, harness: List[str]) -> int:
        """The scenario report said; a harness error (2) when any seed's head and base replayed different scenarios."""
        text = self.files.read_text(report, errors="replace")
        sys.stdout.write(scenario_lines(text))
        return self.harness_error(harness, text) if harness else 0

    def harness_error(self, seeds: List[str], report: str) -> int:
        sys.stdout.write(report)
        said = (f"harness error: head and base replayed different scenarios on seed(s) {' '.join(seeds)} -- the drift "
                "harness couples its draws to what the code asks (scripts/ci/drift_scenario.py); no flip judged")
        self.verdict(said)
        self.actions.annotate("error", f"identity drift harness ({self.cc}, seed {seeds[0]})", said)
        self.actions.summary(f"### identity drift ({self.cc}): HARNESS ERROR\n\n```\n{report}```\n")
        print(f"identity drift ({self.cc}): {said}", flush=True)
        return 2

    # ── the differential ────────────────────────────────────────────────────────────────────

    def seed_diff(self, seed: str, result: Differential) -> int:
        base = self.files.read_text(self.path("base", f"base-{seed}.txt"), errors="replace").strip()
        side, said = diff_side(self.how(seed), base, self.path("base", f"flips-{seed}.tsv"))
        log = self.path(f"diff-{seed}.txt")
        code = self.diff_run(seed, side, said, log)
        if code > 1:
            sys.stdout.write(self.files.read_text(log, errors="replace"))
            return self.no_verdict(f"identity drift ({self.cc}): the differential of seed {seed} could not be read")
        body, summary = diff_lines(self.files.read_text(log, errors="replace"))
        self.files.append_text(self.path("diff.txt"), body)
        result.add(seed, *diff_counts(summary))
        return 0

    def diff_run(self, seed: str, side: List[str], said: str, log: str) -> int:
        """drift_diff.py's stdout into `log`, its stderr this check's."""
        fixtures = self.fixtures
        argv = ["python3", os.path.join(self.root, "scripts/ci/drift_diff.py"), "--cc", self.cc, "--seed", seed, "--head",
                self.path(f"flips-{self.cc}.tsv"), *side, "--base-said", said,
                "--allow", f"{fixtures}/identity-flips-allow.tsv", "--backlog", f"{fixtures}/identity-flip-backlog.tsv",
                "--new-out", self.path(f"new-{seed}.tsv")]
        done = tool_process.capture_loudly(self.runner, tool_process.Command(argv, self.env))
        self.files.write_text(log, done.stdout)
        return done.code

    def differential(self, seeds: List[str], seed_said: str) -> Tuple[int, Differential]:
        self.files.write_text(self.path("diff.txt"), "")
        result = Differential()
        unreadable = any(map(partial(self.seed_diff, result=result), seeds))
        if unreadable:
            return 2, result
        sys.stdout.write(self.files.read_text(self.path("diff.txt"), errors="replace"))
        self.files.write_text(self.path("seed"), result.seed_lines())
        self.annotate_backlog(result.backlog_notice(seed_said))
        return 0, result

    def annotate_backlog(self, notice: Optional[str]) -> None:
        if notice is not None:
            self.actions.annotate("notice", f"identity drift ({self.cc})", notice)

    # ── the verdict, the reproducer, the summary ────────────────────────────────────────────

    def conclude(self, open_divergences: int, in_between: int, result: Differential, seed_said: str) -> None:
        """`in_between`: the values the head served in between on the way to a settled take (TakeFlips.Unsteady.inBetween),
        failed whatever the base did, as a divergence is."""
        self.verdict(f"{open_divergences} divergence(s) from a whole resolve, {in_between} value(s) served in between on the "
                     f"way to a settled take, and {result.new} flip(s) on the way the change adds over its base, beyond the "
                     f"allow-lists; {result.pre} pre-existing (backlog) flip(s) not failed -- seed(s) {seed_said}")
        judged = judged_seeds(result.red, seed_said)
        repro = self.reproducer(judged.replace(" ", ","))
        self.files.write_text(self.path("reproduce.txt"), repro + "\n")
        verdict = self.files.read_text(self.path("verdict.txt"), errors="replace")
        diff = self.files.read_text(self.path("diff.txt"), errors="replace")
        report = self.files.read_text(self.path("report.txt"), errors="replace")
        self.actions.summary(
            f"### identity drift ({self.cc}, seed(s) {seed_said}): incremental vs whole, and the flips the change adds "
            f"over its base\n**{verdict.rstrip()}**\n```\n{diff}```\n"
            f"<details><summary>the head's full report</summary>\n\n```\n{report}```\n</details>\n")
        red = is_red(open_divergences, in_between, result.new)
        if red:
            print(f"identity drift ({self.cc}): red on seed(s) {judged} -- reproduce: {repro}", flush=True)
            self.actions.summary(f"**red on seed(s) {judged}** -- reproduce: `{repro}`\n")

    def new_flips(self) -> List[str]:
        """`new-*.tsv` of the out directory, sorted (none: the pattern itself is what the reproducer is handed)."""
        found = self.files.list(self.out) if self.files.is_dir(self.out) else []
        return [self.path(name) for name in found if name.startswith("new-") and name.endswith(".tsv")]

    def reproducer(self, seeds: str) -> str:
        new = self.new_flips() or [self.path("new-*.tsv")]
        done = self.runner.capture(tool_process.Command(
            ["python3", os.path.join(self.root, "scripts/ci/drift_seeds.py"), "slices", self.cc, self.fixtures,
             self.path(f"drift-{self.cc}.tsv"), *new], self.env))
        return reproduction(self.cc, self.root, seeds, done.stdout)
