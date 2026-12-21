#!/usr/bin/env python3
# Purpose: The fast precheck: before `agentctl land` queues a change, the cheap reasons the landing check would reject it, here
"""THE FAST PRECHECK: before `agentctl land` queues a change, the cheap reasons the landing check would reject it, here,
in seconds instead of after the queue (review 2026-11-06, P1: 68 of 160 rejections in two weeks were lint, commit-rule,
conflict or old-ref ones, and a rejected change waited a median 233 min instead of 25).

  scripts/land-precheck [--base <ref>] [--head <ref>] [--gates-only]

Nine steps, each printed `precheck <step> PASS|FAIL|UNCHECKED|SKIP (<n> s)`, a FAIL with the lines that say why:
  rebase  the change replayed onto <base> (default origin/main) with `git replay` (a branch of its own, gone after), no file; a
          conflict names its files (docs and CLAUDE.md collide most)
  rules   the pre-push hook's own commit-rule and linter checks over <base>..<head>, alone (PREPUSH_ONLY): allowlists,
          driftguards (Fixes-Red / Drift-Slice / Drift-Harness-Refactor / Identity-Design), newchecks, judgements,
          the shellcheck and actionlint checks (the old refs compile after landing, on Main, since 2026-11-21); the
          drift guards and actionlint left the landing check for Main on 2026-12-03 and are asked for here by name
          (PREPUSH_AFTER_LANDING): seconds a change;
          the stranded-trailer rule runs too. Not the red gate: a red main makes a change WAIT, not fail.
  gates   the hook's quality ratchets and generated-file checks that need no sbt, selected by the pushed paths by the hook's
          own plan (GATE_CHECKS: pyquality, jsquality, mobilequality, configquality, nosync, shellgate, catalogue,
          dashboards, metricalerts), alone (PREPUSH_ONLY): ~1 min with a Python change, seconds otherwise. 2026-12-04: of
          the 83 `check (rest)` runs that failed in three days and the 129 changes NOT LANDED in a week, a fifth were one of
          these (pyquality 22 changes, a stale docs/tools.md, nosync, dashboards, jsquality ...), each found only after the
          queue, 10-40 min later, though the precheck passed; `--gates-only` runs just this step (scripts/lane-handback-check)
  compile the test configs of the modules the pushed paths touch and of their dependents (the hook's `--compile-plan`), in
          one scripts/sbt-warm call, before the steps that read what it built: a test or main compile error is found
          here, not by the landing check's `sbt` step, and the cold compile of the production code is paid once, here,
          instead of spending the ratchets' bound and again in the lints (2026-12-04: of 76 `sbt` refusals in a week,
          single changes' compile errors 1, ratchets 40+; 3 of 30 ratchet steps since 2026-12-03 ended UNCHECKED at their
          180 s bound on a cold compile and the lints then compiled it all again); a compile error ends the sbt steps
          (`refused already`)
  ratchets the sbt ratchets that need no test run, when the paths select them (production Scala): the coupling report,
          the effect sites and the quality report over the classes the kept server holds, and their ratchets
          (scripts/ci/coupling_ratchet.py, quality_ratchet.py, the mixed, naming and design rules) -- the hook's `sbt`
          check with PREPUSH_RATCHETS_ONLY=1, no test configs compiled, no spec run (~2 s coupling + ~7 s quality warm,
          plus the incremental compile of the production code the change touched: minutes cold, so past
          PRECHECK_RATCHET_SECONDS it is UNCHECKED and the landing check decides, as for the lints). 2026-12-03: three
          lanes met their ratchet failures only as a landing check's `check (rest): sbt` rejection 1-2 h after queueing
  registry  when a spec or the registry changed, scripts/hooks/lint-registry-missing (~2 s): a repo-reading spec with no row is a
          FAIL naming it (SKIP otherwise)
  lints   the lint specs the hook's registry (scripts/hooks/lint-registry.tsv) selects for the pushed paths, in one
          scripts/sbt-warm call (seconds on a warm checkout; a cold one compiles first), admitted by the governor as a
          landing check's JVM (KINOWO_GOV_CLASS=check, scripts/jvm-gate)
  scripttests  `scripts/run-script-tests --changed <merge base>`: only the self-tests the change selects, in run-script-tests'
          own governed pool, natively (the floor-bash and Docker legs stay the hook's); a failure names its table rows first
          (2026-12-09: scripttests was 10 landing reds since 12-04). A change under a script root (precheck_refusals.SCRIPT_ROOTS)
          selecting at most PRECHECK_SCRIPTTESTS_MAX (30) runs them all; any other selection -- wider, or a change under no
          script root selecting tests by a name or a declared read -- runs those fitting PRECHECK_SCRIPTTESTS_BUDGET (30 s,
          predicted from their last PASS), its own tests first, then the quickest, the step line saying how many ran and how
          many are left to the landing check (scripts/lib/pre_push_hook/precheck_scripttests.py). Run after the sbt steps:
          run-script-tests waits for the governor's own 8-core ticket, and a starved laptop spent the whole 300 s bound on it
          (2026-12-09) before the lints, which have no such wait, could refuse
  tree    last, after whichever steps ran: no tracked file differs, by name or content, from the start of the run -- a check
          never modifies the tree it checks (a lint spec rewriting a generated file FAILs here naming it, instead of leaving a
          tree `agentctl land` refuses); UNCHECKED when git cannot say
A rebase or rules FAIL ends the checks there: the gates, ratchets and lints are SKIPped (`refused already`), so a refusal the cheap
steps find comes back in seconds, never after the lints' wait on sbt; the tree step still runs.
A refusal names what failed (scripts/lib/pre_push_hook/precheck_refusals.py): agentctl's NOT LANDED line quotes a refused step's first two lines
that are not noise, so each step's detail starts with the entries -- a ratchet's `<heading>: <kind and key>`, an sbt step's
`failing specs:` and failing tests, a self-test run's table rows, a conflict's files -- and drops the hook's chatter.
Last line: `PRECHECK PASS (<n> s)`, `PRECHECK FAIL: <steps> (<n> s)` or `PRECHECK UNCHECKED: <steps> (<n> s)`.
Exit 0 pass, 1 a step refused the change, 2 a step could not run (sbt never came up, a bound ran out): agentctl land
queues the change anyway then, and the landing check judges it.

Bounds: PRECHECK_RULES_SECONDS (300), PRECHECK_GATES_SECONDS (240), PRECHECK_COMPILE_SECONDS (420), PRECHECK_SCRIPTTESTS_SECONDS (300), PRECHECK_SCRIPTTESTS_MAX (30 tests), PRECHECK_SCRIPTTESTS_BUDGET (30 s), PRECHECK_RATCHET_SECONDS (180), PRECHECK_LINT_SECONDS (300)."""
from __future__ import annotations

import hashlib
import os
import re
import sys
from dataclasses import dataclass, replace
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

# No bytecode of its own imports (scripts/lib): a precheck beside `run-script-tests` in one worktree left
# scripts/lib/pre_push_hook/__pycache__, which that run's tree check named as a test's POLLUTE (as run-script-tests does itself).
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from land_precheck_lines import final_line  # noqa: E402
from pre_push_hook.precheck_refusals import (refusal_detail, script_test_detail, touches_specs_or_registry,
                                                  registry_verdict)  # noqa: E402
from pre_push_hook.precheck_scripttests import Limits, Runs, durations_path, script_test_plan  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOL = "land-precheck"
PURPOSE = "The fast precheck: before `agentctl land` queues a change, the cheap reasons the landing check would reject it, here"
RULE_CHECKS = "allowlists driftguards newchecks judgements shellcheck actionlint"
# the two of them that run after landing, on Main (the owner, 2026-12-03; pre_push_plan.AFTER_LANDING), asked for here:
# seconds a change, and a commit message Main's commit rules would refuse cannot be mended on main, only answered later
AFTER_LANDING = "driftguards actionlint"
# the landing check's `check (rest)` jobs that failed on the change's own files and need no sbt run: the hook selects each
# by the pushed paths, so a change touching none of their files costs nothing
GATE_CHECKS = "pyquality jsquality mobilequality configquality nosync shellgate catalogue dashboards metricalerts"
MODULES = ("common", "scrapers", "repochecks", "worker", "web")
BOUND_ENDED = (124, 137)
BOUNDS = {"PRECHECK_RULES_SECONDS": "300", "PRECHECK_GATES_SECONDS": "240"}
DETAIL_LINES = 40
REAL_FAILURE = re.compile(r"\*\*\* FAILED|Failed tests:|\[error\].*\.scala:[0-9]+")
SBT_NEVER_RAN = re.compile(r"failed to connect to server|sbt server did not start|server disconnected|JVM slot")


def hook_verdict(code: int) -> str:
    """A hook run's step status: PASS, UNCHECKED when its bound ended it, else FAIL."""
    return "PASS" if code == 0 else "UNCHECKED" if code in BOUND_ENDED else "FAIL"


@dataclass(frozen=True)
class TreeState:
    """The tracked files' changes against HEAD: `git status --porcelain` and a digest of `git diff HEAD`."""
    names: str
    content: str


def tree_verdict(before: Optional[TreeState], after: Optional[TreeState]) -> str:
    """The `tree` step: PASS when the tracked files read alike before and after the checks, UNCHECKED when git could not
    say (never a PASS read off a failed git), else FAIL."""
    if before is None or after is None:
        return "UNCHECKED"
    return "PASS" if before == after else "FAIL"


REPLAYED_REF = "refs/heads/precheck-rebased"  # + this run's pid: a local branch naming the head to git replay, deleted after


class Died(Exception):
    """A failure of the tool itself (`die`: exit 1) or a command line it does not take (`usage_error`: exit 2)."""

    def __init__(self, message: str, status: int = 1) -> None:
        super().__init__(message)
        self.status = status


@dataclass(frozen=True)
class Options:
    base: str = "origin/main"
    head: str = "HEAD"
    help: bool = False
    gates_only: bool = False


def parse(argv: Sequence[str]) -> Options:
    options, rest = Options(), list(argv)
    while rest:
        word = rest.pop(0)
        if word in ("--base", "--head"):
            if not rest:
                raise Died(f"{word} needs a value", 2)
            options = replace(options, **{word[2:]: rest.pop(0)})
        elif word == "--gates-only":
            options = replace(options, gates_only=True)
        elif word in ("-h", "--help"):
            return Options(help=True)
        else:
            raise Died(f"unknown argument {word}", 2)
    return options


def lint_command(plan: str) -> str:
    """The one sbt-warm argument of a `module:spec` plan: a `testOnly` of each module's specs, `; ` between."""
    parts: List[str] = []
    for module in MODULES:
        specs = [line[len(module) + 1:] for line in plan.splitlines() if line.startswith(f"{module}:")]
        if specs:
            parts.append(f"{module}/Test/testOnly {' '.join(specs)}")
    return "; ".join(parts)


@dataclass(frozen=True)
class Replayed:
    """A replay's outcome: the rebased commit, or (sha empty) why git refused."""
    sha: str
    why: str = ""

    @property
    def ok(self) -> bool:
        return bool(self.sha)


def refusal_why(base: str, conflict_lines: Sequence[str], stderr: str) -> str:
    conflicts = sorted(set(conflict_lines))
    if not conflicts:
        return stderr
    return (f"conflicts with {base} in: {''.join(c + ' ' for c in conflicts)}"
            f"-- rebase onto {base} and resolve them before landing")


def replayed_head(output: str, ref: str) -> Optional[str]:
    """The rebased commit `git replay --ref-action=print` names for `ref`: its `update <ref> <new> <old>` line."""
    for line in output.splitlines():
        words = line.split()
        if len(words) == 4 and words[:2] == ["update", ref]:
            return words[2]
    return None


def sbt_verdict(code: int, text: str) -> Tuple[str, str]:
    """An sbt step's status and detail: PASS, UNCHECKED (its bound ran out or sbt never came up; the text), else FAIL (the
    failure's own lines)."""
    if code == 0:
        return "PASS", ""
    if code in BOUND_ENDED or sbt_never_ran(text):
        return "UNCHECKED", text
    return "FAIL", refusal_detail(text)


def sbt_never_ran(log: str) -> bool:
    return not REAL_FAILURE.search(log) and bool(SBT_NEVER_RAN.search(log))


def shown_detail(status: str, detail: str) -> str:
    """The last lines of a step's detail, indented, for a step that did not pass ("" for a pass or a blank detail)."""
    if not detail.strip() or status == "PASS":
        return ""
    return "".join(f"    {line}\n" for line in detail.splitlines()[-DETAIL_LINES:])


def marked(status: str, wanted: str, step: str) -> str:
    """` <step>` for the list of the steps ended as `wanted`, "" for any other status."""
    return f" {step}" if status == wanted else ""


def without_gitops_flag(env: Mapping[str, str]) -> Dict[str, str]:
    """The environment minus an inherited PREPUSH_GITOPS (the checkout's own manifests decide it)."""
    return {k: v for k, v in env.items() if k != "PREPUSH_GITOPS"}


class Precheck:
    def __init__(self, runner: tool_process.Runner, files: Files, env: Mapping[str, str], options: Options, tmp: str) -> None:
        self.runner, self.files, self.env, self.options, self.tmp = runner, files, dict(env), options, tmp
        self.git = tool_git.Git(runner, env, ".")
        self.started = machine.monotonic()
        self.failed = ""
        self.unchecked = ""

    def seconds(self, since: float) -> int:
        return int(machine.monotonic() - since)

    def report(self, step: str, status: str, since: float, detail: str = "", note: str = "") -> None:
        print(f"precheck {step} {status} ({self.seconds(since)} s){': ' + note if note else ''}")
        print(shown_detail(status, detail), end="")
        self.failed += marked(status, "FAIL", step)
        self.unchecked += marked(status, "UNCHECKED", step)
        sys.stdout.flush()

    def bound(self, variable: str, default: str) -> float:
        return float(self.env.get(variable, default))

    def logged(self, name: str, argv: Sequence[str], env: Mapping[str, str], seconds: float) -> Tuple[int, str]:
        """`argv` with stdout and stderr in one file of the scratch directory, ended past `seconds`: its exit and text."""
        path = os.path.join(self.tmp, name)
        code = self.runner.run(tool_process.Command(list(argv), env, log=path, timeout=seconds))
        return code, self.files.read_text(path, errors="replace")

    def replay(self, base_sha: str, head_sha: str, merge_base: str) -> Replayed:
        """The head itself when the branch already sits on the base, else its replay onto it."""
        return Replayed(head_sha) if merge_base == base_sha else self.replayed(base_sha, head_sha, merge_base)

    def rebase(self, base_sha: str, head_sha: str, merge_base: str) -> str:
        """The change replayed onto the base in memory, never in the worktree: the commit `agentctl land` would push, which
        every later step judges (else main's newer ratchet-table rows read as reversed by a branch cut before them,
        2026-12-11). The head itself when nothing moved; "" when the replay refused."""
        since = machine.monotonic()
        rebased = self.replay(base_sha, head_sha, merge_base)
        if rebased.ok:
            self.report("rebase", "PASS", since)
            return rebased.sha
        self.report("rebase", "FAIL", since, rebased.why)
        return ""

    def replayed(self, base_sha: str, head_sha: str, merge_base: str) -> Replayed:
        """The change replayed onto the base: its rebased commit, or why git refused (a conflict names its files)."""
        # git replay prints an update only for a range ending at a branch (git 2.53, CI's ubuntu, has no --ref=), so the
        # head is named by a branch of this run's own for the replay alone; --ref-action=print moves no ref itself
        ref = f"{REPLAYED_REF}-{os.getpid()}"
        self.git.call("update-ref", ref, head_sha, quiet=True)
        try:
            replay = self.git.call("replay", "--ref-action=print", "--onto", base_sha, f"{merge_base}..{ref}", quiet=True)
        finally:
            self.git.call("update-ref", "-d", ref, quiet=True)
        sha = replayed_head(replay.stdout, ref) if replay.code == 0 else None
        if sha is not None:
            return Replayed(sha)
        # merge-tree exits 1 on a conflict, and says the files then
        merged = self.git.call("merge-tree", "--write-tree", "--name-only", "--no-messages", base_sha, head_sha, quiet=True)
        return Replayed("", refusal_why(self.options.base, merged.stdout.splitlines()[1:], replay.stderr))

    def hook_checks(self, step: str, checks: str, extra: Mapping[str, str], bound: str, base_sha: str, head_sha: str) -> None:
        """The hook's own `checks` alone over the range (PREPUSH_ONLY, --checks-only), the step's verdict from its exit."""
        since = machine.monotonic()
        env = {**self.env, "PREPUSH_NO_REUSE": "1", "PREPUSH_ONLY": checks, **extra}
        code, text = self.logged(step, ["scripts/hooks/pre-push", "--checks-only", f"{base_sha}..{head_sha}"], env,
                                 self.bound(bound, BOUNDS[bound]))
        verdict = hook_verdict(code)
        self.report(step, verdict, since, refusal_detail(text) if verdict == "FAIL" else text)

    def rules(self, base_sha: str, head_sha: str) -> None:
        """The hook's commit-rule and linter checks, alone."""
        self.hook_checks("rules", RULE_CHECKS, {"PREPUSH_AFTER_LANDING": AFTER_LANDING}, "PRECHECK_RULES_SECONDS", base_sha, head_sha)

    def gates(self, base_sha: str, head_sha: str) -> None:
        """The hook's quality ratchets and generated-file checks, alone: it selects them by the pushed paths."""
        self.hook_checks("gates", GATE_CHECKS, {}, "PRECHECK_GATES_SECONDS", base_sha, head_sha)

    def plan_of(self, mode: str, names: str, env: Mapping[str, str]) -> str:
        """What the hook's plan mode selects for the changed paths `names`."""
        return self.runner.capture(tool_process.Command(["scripts/hooks/pre-push", mode], env, input=names,
                                                        stderr_through=True)).stdout.strip()

    def plans_of(self, modes: Sequence[str], names: str, env: Mapping[str, str]) -> str:
        """What the hook's plan `modes` select for the changed paths `names`, together."""
        return "".join([self.plan_of(mode, names, env) for mode in modes])

    def changed_names(self, base_sha: str, head_sha: str) -> str:
        """The paths the change touches, a line each."""
        return self.git.out("diff", "--name-only", "--no-renames", f"{base_sha}...{head_sha}") or ""

    def judged(self, step: str, code: int, text: str, since: float) -> None:
        """An sbt step's verdict: PASS, UNCHECKED when its bound ran out or sbt never came up, else FAIL with the
        failure's own lines."""
        status, detail = sbt_verdict(code, text)
        self.report(step, status, since, detail)

    def ratchets(self, base_sha: str, head_sha: str, names: str) -> None:
        """The coupling and quality ratchets alone, when the pushed paths select them, in the checkout's kept sbt server."""
        since = machine.monotonic()
        if not self.plans_of(("--coupling-plan", "--quality-plan"), names, self.env):
            return self.report("ratchets", "SKIP", since)
        env = {**self.env, "PREPUSH_NO_REUSE": "1", "PREPUSH_ONLY": "sbt", "PREPUSH_RATCHETS_ONLY": "1",
               "KINOWO_GOV_CLASS": self.env.get("KINOWO_GOV_CLASS", "check")}
        code, text = self.logged("ratchets", ["scripts/hooks/pre-push", "--checks-only", f"{base_sha}..{head_sha}"], env,
                                 self.bound("PRECHECK_RATCHET_SECONDS", "180"))
        self.judged("ratchets", code, text, since)

    def compile(self, names: str) -> None:
        """The test configs of the modules the pushed paths touch (and their dependents') compiled once, in the
        checkout's kept sbt server, before the steps that read what it built: a compile error was a landing check's `sbt`
        refusal (3 of 76 in a week), and a cold compile spent the ratchets' 180 s, which ended it UNCHECKED, then ran
        again inside the lints (3 of 30 changes, 2026-12-03)."""
        since = machine.monotonic()
        planned = self.plan_of("--compile-plan", names, self.env).split()
        if not planned:
            return self.report("compile", "SKIP", since)
        env = {**self.env, "KINOWO_GOV_CLASS": self.env.get("KINOWO_GOV_CLASS", "check")}
        code, text = self.logged("compile", ["scripts/sbt-warm", "; ".join(planned)], env,
                                 self.bound("PRECHECK_COMPILE_SECONDS", "420"))
        self.judged("compile", code, text, since)

    def script_tests(self, merge_base: str, names: str) -> None:
        """The self-tests the change selects (`run-script-tests --changed`: the tests whose test, tool or read files changed,
        in its own governed pool), as precheck_scripttests plans them: all of a script change's up to
        PRECHECK_SCRIPTTESTS_MAX, else -- a wider selection, or one under no script root -- those fitting
        PRECHECK_SCRIPTTESTS_BUDGET, the change's own first, the step line saying how many ran and how many are left to
        the landing check (until 2026-12-12 such a change ran none, and the landing check met 16 of 21 refusals first)."""
        since = machine.monotonic()
        changed = ["scripts/run-script-tests", "--changed", merge_base]
        code, listing = self.logged("scripttests-list", [*changed, "--list"], self.env, 60)
        limits = Limits(int(self.bound("PRECHECK_SCRIPTTESTS_MAX", "30")), self.bound("PRECHECK_SCRIPTTESTS_BUDGET", "30"))
        plan = script_test_plan(code, listing, names, self.files.read_text_or(durations_path(self.env), ""), limits)
        if plan.runs is Runs.NONE:
            return self.report("scripttests", "SKIP", since, "", plan.note)
        code, text = self.logged("scripttests", [*changed, *plan.tests], self.env,
                                 self.bound("PRECHECK_SCRIPTTESTS_SECONDS", "300"))
        verdict = hook_verdict(code)
        self.report("scripttests", verdict, since, script_test_detail(verdict, text), plan.note)

    def with_gitops(self) -> Dict[str, str]:
        """The environment the lints run in. The specs reading the GitOps manifests (`@gitops` rows) run only over
        manifests infra/bin/fetch-gitops put in THIS checkout, as the hook does: an inherited PREPUSH_GITOPS=1 over a
        checkout without them failed every such spec and refused a sound change (2026-11-08). A fetch that fails leaves
        them to the hook, which fetches and blocks itself."""
        env = without_gitops_flag(self.env)
        if self.fetched_gitops(env):
            env["PREPUSH_GITOPS"] = "1"
        return env

    def fetched_gitops(self, env: Dict[str, str]) -> bool:
        """Whether this checkout has the GitOps manifests now: the fetch ran (its script is here) and succeeded."""
        fetch = "infra/bin/fetch-gitops"
        if not os.access(fetch, os.X_OK):
            return False
        fetched = {**env, "KINOWO_GITOPS_DEST": os.path.join(os.getcwd(), "infra/kubernetes")}
        code, _ = self.logged("fetch-gitops", [fetch], fetched, self.bound("PRECHECK_GITOPS_SECONDS", "90"))
        return code == 0

    def lints(self, names: str) -> None:
        """The registry's selection for the pushed paths, in the checkout's kept sbt server."""
        since = machine.monotonic()
        env = self.with_gitops()
        planned = self.plan_of("--lint-plan", names, env)
        if not planned:
            return self.report("lints", "SKIP", since)
        # a landing check's JVM to the governor, which evicts an idle kept server for it (scripts/jvm-gate)
        env["KINOWO_GOV_CLASS"] = env.get("KINOWO_GOV_CLASS", "check")
        code, text = self.logged("lints", ["scripts/sbt-warm", lint_command(planned)], env,
                                 self.bound("PRECHECK_LINT_SECONDS", "300"))
        self.judged("lints", code, text, since)

    def registry(self, names: str) -> None:
        """The lint registry's own check, seconds: a repo-reading spec with no row selects no lint, so the lints alone pass it and
        the landing check's sbt step refused it (AmondoClientSpec, 2026-12-12: "sbt (no failing test named)")."""
        since = machine.monotonic()
        if not touches_specs_or_registry(names):
            return self.report("registry", "SKIP", since)
        code, text = self.logged("registry", ["scripts/hooks/lint-registry-missing"], self.env, self.bound("PRECHECK_RULES_SECONDS", "300"))
        status, detail = registry_verdict(code, text)
        self.report("registry", status, since, detail)

    def skip_refused(self, steps: Sequence[str]) -> None:
        for step in steps:
            print(f"precheck {step} SKIP (0 s): refused already by{self.failed}")

    def tracked_state(self) -> Optional[TreeState]:
        """The tracked files' changes against HEAD: their names (status) and their content (the diff), None when git could
        not say. The content too: a check rewriting a file already modified keeps its status line as it was."""
        names = self.git.out("status", "--porcelain", "--untracked-files=no", quiet=True)
        content = self.git.out("diff", "HEAD", "--binary", "--no-ext-diff", "--no-textconv", quiet=True)
        return None if names is None or content is None else TreeState(names, hashlib.sha256(content.encode()).hexdigest())

    def tree_unchanged(self, before: Optional[TreeState]) -> None:
        """A check never modifies the tree it checks (2026-12-07: a lint spec rewrote the apps' catalog seeds, and the lane's
        dirty tree then refused its own landing): a tracked file changed since the start is a FAIL naming it."""
        since = machine.monotonic()
        after = self.tracked_state()
        verdict = tree_verdict(before, after)
        self.report("tree", verdict, since, "" if after is None else
                    "a check rewrote checked-in files, regenerate and commit them:\n" + after.names)

    def finish(self) -> int:
        line, code = final_line(self.failed, self.unchecked, self.seconds(self.started))
        print(line)
        return code

    def commit(self, ref: str) -> str:
        sha = self.git.out("rev-parse", "--verify", "-q", f"{ref}^{{commit}}", quiet=True)
        if sha is None:
            raise Died(f"no commit {ref}")
        return sha.strip()

    def require_full_clone(self) -> None:
        shallow = (self.git.out("rev-parse", "--is-shallow-repository", quiet=True) or "").strip()
        # every worktree shares .git/shallow: a rebase replays from the graft, merge-base and cherry lie (2026-12-14)
        if shallow == "true":
            raise Died("this clone is SHALLOW (.git/shallow), so a rebase, merge-base or cherry reads a history that "
                       "stops at the graft: run `git fetch --unshallow`, then land again")

    def run(self) -> int:
        self.require_full_clone()
        base_sha, head_sha = self.commit(self.options.base), self.commit(self.options.head)
        merge_base = self.git.out("merge-base", base_sha, head_sha, quiet=True)
        if merge_base is None:
            raise Died(f"no merge base of {self.options.base} and {self.options.head}")
        before = self.tracked_state()
        self.steps(base_sha, head_sha, merge_base.strip())
        self.tree_unchanged(before)  # after every step that ran, a refused one's too
        return self.finish()

    def steps(self, base_sha: str, head_sha: str, merge_base: str) -> None:
        if self.options.gates_only:
            return self.gates(base_sha, head_sha)
        head_sha = self.rebase(base_sha, head_sha, merge_base) or head_sha  # a refused rebase ends the checks below
        self.rules(base_sha, head_sha)
        # A change the rebase or the commit rules refuse comes back now, in seconds: the lints wait on sbt (and on a
        # JVM slot first), so a missing trailer came back 308 s after queueing (2026-11-17). Fix it and land again.
        if self.failed:
            return self.skip_refused(("gates", "registry", "compile", "ratchets", "lints", "scripttests"))
        names = self.changed_names(base_sha, head_sha)  # read once: every step below selects by these paths
        self.gates(base_sha, head_sha)
        self.registry(names)
        self.compile(names)
        if " compile" in self.failed:
            # the ratchets and the lints would meet the same compile error, minutes of sbt later
            self.skip_refused(("ratchets", "lints"))
        else:
            self.ratchets(base_sha, head_sha, names)
            self.lints(names)
        # last: run-script-tests asks the governor for its own ticket (8 cores), and a starved laptop made the first run
        # wait its whole 300 s bound before the sbt steps (2026-12-09), which have no such wait; their refusals come first
        self.script_tests(merge_base, names)


def precheck(argv: Sequence[str], environ: Mapping[str, str]) -> int:
    options = parse(argv)
    if options.help:
        print(f"Purpose: {PURPOSE}\n\n{__doc__}")
        return 0
    runner = tool_git.shared_runner()
    top = tool_git.Git(runner, environ, ".").out("rev-parse", "--show-toplevel")
    if top is None:
        return 2
    machine.enter(top.strip())
    files = Files.here()
    with files.scratch("land-precheck-") as tmp:
        return Precheck(runner, files, environ, options, tmp).run()


def main(argv: Sequence[str], environ: Mapping[str, str]) -> int:
    tool_cli.raise_on_signals()
    try:
        return precheck(argv, environ)
    except Died as e:
        print(f"{TOOL}: {e}", file=sys.stderr)
        if e.status == 2:
            print(f"{TOOL}: see {TOOL} --help", file=sys.stderr)
        return e.status
    except tool_cli.Interrupted as e:
        return 128 + e.signum


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
