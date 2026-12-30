"""THE PRE-PUSH HOOK'S RUN (scripts/hooks/pre-push execs `scripts/pre_push.py <hook> --run [args]`; its header says
what every step guards): where it runs (pre_push_tree), what is pushed and the checks its paths and messages select
(pre_push_push, the selection pre_push_modes answers), the red gate and the stranded trailers (pre_push_gate), the
known-red baseline, the reuse and a remote pass (pre_push_reuse), then each check (pre_push_checks: pre_push_registry's,
each a process of its own) and the verdict. pre_push_run_test.py holds it black-box."""
from __future__ import annotations

import os
import signal
from types import FrameType
from typing import IO, Dict, List, MutableMapping, Optional, Sequence

from processes import machine
from pre_push_hook import pre_push_checks as running
from pre_push_hook import pre_push_gate as gating
from pre_push_hook.plan import pre_push_modes as modes
from pre_push_hook.plan import pre_push_plan as planning
from pre_push_hook import pre_push_push as pushed
from pre_push_hook import pre_push_reuse as reuse
from pre_push_hook import pre_push_steps as steps
from pre_push_hook import pre_push_tree as where
from pre_push_hook.pre_push_names import GIT_VARIABLES
from pre_push_hook.plan.pre_push_repo import Recorded, Repo, Say, Terminal
from seams.tool_files import Files, LocalDisk

# THE JOB'S SPLIT IS THIS RUN'S ALONE: the checks read them from the run's state, never exported to what they run
SPLIT_VARIABLES = ("PREPUSH_ONLY", "PREPUSH_ELSEWHERE", "PREPUSH_HEAVY_ROWS", "PREPUSH_HEAVY_MONGODB_URI",
                   "PREPUSH_HEAVY_MONGODB_DB", "PREPUSH_IDENTITY_SHARD", "PREPUSH_IDENTITY_PLAN",
                   "PREPUSH_RATCHETS_ONLY")


class Ended(Exception):
    """The run is over, with this exit status."""

    def __init__(self, code: int) -> None:
        super().__init__(code)
        self.code = code


def ended_by(signum: int, _frame: Optional[FrameType]) -> None:
    raise Ended(128 + signum)


def sbt_requested(checks: List[str], sbt_skipped: bool) -> bool:
    """Whether the checks to run include one that builds with sbt."""
    return any(c in ("sbt", "identity") for c in checks) and not sbt_skipped


def placed_state(checks: List[str], why: str, client: bool) -> Dict[str, str]:
    """The state the area tests and sbt read about where they run: whether the identity area is asked, and whether sbt goes
    through a kept client (the isolation says so, or the identity area runs in the checkout itself)."""
    area = "identity" in checks
    return {"area_tests": "identity " if area else "", "sbt_client": "1" if client or (not why and area) else "0"}


class Run:
    """One run of the hook over the checkout at `repo.cwd`."""

    def __init__(self, hook: str, args: List[str], repo: Repo, say: Say, stdin: IO[str]) -> None:
        self.hook, self.args, self.repo, self.say, self.stdin = hook, args, repo, say, stdin
        self.files = repo.files
        self.env = repo.env
        self.started = machine.monotonic()
        # an explicit template: macOS's bare `mktemp -d` ignores $TMPDIR and always uses the user's own temp area
        self.tmp = machine.output(["mktemp", "-d", f"{self.env.get('TMPDIR', '/tmp').rstrip('/')}/tmp.XXXXXXXXXX"],
                                  env=self.env)[1].strip()
        self.files.write_bytes(f"{self.tmp}/{where.OWNER_FILE}", str(os.getpid()).encode())
        self.starter = running.Processes(hook, self.files, self.env, repo.cwd, f"{self.tmp}/state.json")
        self.state = self.starter.state
        self.state.update({"root": repo.cwd, "tmp": self.tmp})
        self.push = pushed.Push()
        self.paths: List[str] = []
        self.drift: List[str] = []
        self.checks: List[str] = []
        self.head = self.base = self.base_commit = self.baseline = self.baseline_note = ""
        self.gate_state = "not-main"
        self.tree: Optional[str] = None
        self.keep_tmp = False
        self.red_gate: Optional[Recorded] = None  # a dry run's refusal, held to be said last
        self.failed_checks: List[str] = []

    # ── the selection, asked of pre_push_modes in this process ──
    def ask(self, mode: str, paths: Sequence[str]) -> Optional[List[str]]:
        checkout = modes.Checkout(self.files, os.path.dirname(self.hook), self.env, self.selection_run)
        code, out = modes.answer(checkout, mode, [], "".join(p + "\n" for p in paths))
        return [line for line in out.split("\n") if line] if code == 0 else None

    def selection_run(self, argv: Sequence[str], text: str) -> "tuple[int, str]":
        return machine.output(argv, text, cwd=self.repo.cwd, env=self.env)

    def plan(self, paths: List[str]) -> Optional[List[str]]:
        return self.ask("--plan", paths)

    def skipped(self, check: str) -> bool:
        return check in self.env.get("PREPUSH_SKIP", "").split()

    # ── what is pushed ──
    def read_push(self) -> pushed.Push:
        source = steps.push_source(self.args)
        if source is steps.PushSource.GIT_STDIN:
            return self.push_from_stdin()
        if source is steps.PushSource.DRY_WITHOUT_RANGE:
            return self.refuse_dry_run()
        return pushed.dry_run(self.args)

    def refuse_dry_run(self) -> pushed.Push:
        self.say.raw(f"{self.hook}: line 1: 2: {self.args[0]} A..B\n")
        raise Ended(1)

    def push_from_stdin(self) -> pushed.Push:
        push = pushed.from_stdin(self.repo, self.say, self.stdin.read())
        self.squash_guard(push)
        return push

    def squash_guard(self, push: pushed.Push) -> None:
        """THE SQUASH GUARD: agentctl refuses a push to main returning files to an older main (where it is installed)."""
        agentctl = f"{self.env.get('HOME', '')}/bin/agentctl"
        installed = where.runnable(agentctl)
        if steps.squash_guarded(push.to_main, installed):
            self.refuse_squash(agentctl, push)

    def refuse_squash(self, agentctl: str, push: pushed.Push) -> None:
        self.say.flush()
        if self.squash_check(agentctl, push) != 0:
            raise Ended(1)

    def squash_check(self, agentctl: str, push: pushed.Push) -> int:
        return machine.run([agentctl, "prepush-check", "--hook", *steps.remote_and_url(self.args)],
                           machine.Ran(self.repo.cwd, self.env), push.pushed)[0]

    def nothing_pushed(self) -> None:
        if self.push.ranges:
            return
        if self.push.measure_only and not self.push.other:
            self.say.log("measure/ or check/ branch: a CI run's ref, never landed -- nothing to check")
        if self.push.tag_only and not self.push.other:
            self.say.log("tag push: a tag changes nothing main builds -- nothing to check")
        raise Ended(0)

    # ── the red gate (pre_push_gate) ──
    def gate(self) -> None:
        if not self.push.to_main:
            return
        lint = f"{os.path.dirname(self.hook)}/../ci/trailers.py"
        ranges = [w for r in self.push.ranges for w in ("--range", r)]
        if self.files.is_file(lint):
            self.repo.status(["python3", lint, "lint", *ranges],
                             timeout=float(self.env.get("PREPUSH_TRAILER_LINT_SECONDS", "20")))
        self.warn_frozen_rows(ranges)
        if self.skipped("trailers"):
            self.say.warn("trailers SKIPPED (PREPUSH_SKIP)")
        elif not gating.Gate.of(self.repo, self.say).stranded_trailers(self.push.ranges):
            raise Ended(1)
        self.gate_state = self.judge_gate()

    def warn_frozen_rows(self, ranges: Sequence[str]) -> None:
        """THE FROZEN-ROWS WARNING (never a refusal): the frozen ratchet rows of the pushed files that did not fall."""
        warning = f"{os.path.dirname(self.hook)}/../ci/frozen_rows_warn.py"
        if self.files.is_file(warning):
            self.repo.status(["python3", warning, *ranges],
                             timeout=float(self.env.get("PREPUSH_FROZEN_ROWS_SECONDS", "20")))

    def judge_gate(self) -> str:
        p = self.push
        if self.skipped("redgate"):
            self.say.warn("redgate SKIPPED (PREPUSH_SKIP)")
            return "skipped"
        for flag, mode, when in ((p.verify_only, "verify-only", "the change is"), (p.fast_only, "fast-only",
                                  "the batch is"), (p.checks_only, "checks-only", "these commits are")):
            if flag:
                self.say.log(f"--{mode}: the red gate is not judged (it is when {when} pushed)", True)
                return mode
        self.say.flush()
        if p.dry_range:
            return self.judge_for_dry_run()
        landing, state = gating.Gate.of(self.repo, self.say).judge(p.ranges)
        if not landing:
            raise Ended(1)
        return state

    def judge_for_dry_run(self) -> str:
        """A `--range` dry run judges the gate as a push does but never stops at it: every check still runs, and a
        refusal is said last (`report_gate`), so a red main hides no ratchet's failure (2026-12-03: three lanes saw their
        sbt ratchets fail only in the landing queue). A green or readable gate speaks at once, as before."""
        held = Recorded()
        landing, state = gating.Gate.of(self.repo, held).judge(self.push.ranges)
        if landing:
            held.replay(self.say)
            return state
        self.red_gate = held
        return state or "refused"

    def report_gate(self, code: int) -> int:
        """The dry run's last word when the red gate refused: its lines, then one line naming it beside any failed
        checks; the exit is nonzero for either (a stall's 75 kept)."""
        if self.red_gate is None:
            return code
        self.say.flush()
        self.red_gate.replay(self.say)
        also = f"; checks failed:{''.join(' ' + c for c in self.failed_checks)}" if self.failed_checks else \
            ("; the checks that ran are clear" if code == 0 else "")
        self.say.warn(f"dry run: the RED GATE REFUSES this push{also}. Fix the failing checks above, then the gate "
                      "(Fixes-Red: trailers, or wait for main to be green); only a real push is held by the gate.")
        return code or 1

    # ── the paths and the checks they select ──
    def read_changed(self) -> None:
        found = pushed.changed(self.repo, self.say, self.push.ranges)
        if found is None:
            raise Ended(1)
        if not found.drift:
            raise Ended(0)
        self.paths, self.drift = found.paths, found.drift
        code, head = self.repo.git("rev-parse", "--verify", self.push.ranges[-1].split("..", 1)[1] + "^{commit}")
        if code != 0:
            raise Ended(1)
        self.head, self.base = head.strip(), self.push.ranges[0].split("..", 1)[0]

    def read_baseline(self) -> None:
        folder = self.env.get("PREPUSH_BASELINE_DIR", "")
        if not folder:
            return
        commit = self.repo.git_out("rev-parse", "--verify", "-q", f"{self.base}^{{commit}}").strip()
        self.base_commit = commit
        path = f"{folder}/{commit}"
        if len(self.push.ranges) != 1:
            self.baseline_note = (f"no known-red baseline for a push of {len(self.push.ranges)} ranges: every failing "
                                  "check blocks")
        elif not commit or not os.access(path, os.R_OK):
            self.baseline_note = f"no known-red baseline for base {commit[:10]} in {folder}: every failing check blocks"
        elif self.files.read_text_or(path, "").split("\n", 1)[0] != f"pre-push baseline {commit}":
            self.baseline_note = f"{path} does not start 'pre-push baseline {commit}': every failing check blocks"
        else:
            self.baseline = path

    def planned_checks(self) -> List[str]:
        """What the paths select (the checks so far when none changed); the push is blocked when the selection fails."""
        if not self.paths:
            return self.checks
        return self.answered(self.plan(self.paths))

    def answered(self, planned: Optional[List[str]]) -> List[str]:
        if planned is None:
            self.say.warn("the selection (scripts/pre_push.py --plan) failed: the push is BLOCKED")
            raise Ended(1)
        return planned

    def fast_checks(self) -> List[str]:
        if not self.push.fast_only:
            return self.checks
        return pushed.fast_select(self.repo, self.plan, self.checks, self.paths, self.head)

    def select(self) -> None:
        self.checks = self.planned_checks()
        self.checks = self.fast_checks()
        self.verify_extras()
        asked = planning.asked_for(self.env.get("PREPUSH_AFTER_LANDING", ""))
        # the checks a message brings (a Fixes-Red's drift guards and drift rows) run after landing too, unless asked for
        self.checks = planning.before_landing(pushed.with_trailer_checks(self.repo, self.push.ranges, self.checks), asked)
        self.checks = pushed.without_moved_areas(self.repo, self.say, self.plan, self.push.ranges, self.checks)
        self.drift_check(asked)
        self.checks = pushed.split(self.say, self.env, self.checks)

    def verify_extras(self) -> None:
        """--verify-only: THE REPO-WIDE SELF-TESTS a changed path's readers hold, and the touched modules' unit tests."""
        self.state["scripttests_readers"] = ""
        if self.push.verify_only:
            self.add_verify_checks()

    def add_verify_checks(self) -> None:
        held = self.readers_hold()
        extras = steps.verify_extras(held, self.ask("--unit-plan", self.paths), self.checks)
        self.state["scripttests_readers"] = extras.readers
        self.checks = extras.checks

    def readers_hold(self) -> bool:
        """Whether a changed path is one a REPO-WIDE self-test reads (run-script-tests --reads: their globs), when the
        script tests are not run anyway."""
        runner = "scripts/run-script-tests"
        if "scripttests" in self.checks or not self.paths or "--readers" not in self.files.read_text_or(runner, ""):
            return False  # run anyway, nothing changed, or an older runner without --readers
        return pushed.readers_selected(self.reader_globs(runner), self.paths)

    def reader_globs(self, runner: str) -> List[str]:
        return machine.output([runner, "--reads"], cwd=self.repo.cwd, env=self.env)[1].split("\n")

    def drift_check(self, asked: "set[str]") -> None:
        """The drift rows a Fixes-Red or a check's birth claims (`identitydrift`): after landing, on Main's Identity takes
        rows (the owner, 2026-12-03), so judged here only when asked for."""
        if "identitydrift" not in asked:
            return
        claims = pushed.drift_claims(self.repo, self.say, self.files.is_file, self.push, self.drift)
        if claims is None:
            raise Ended(1)
        self.state["drift_reds"], self.state["drift_birth"] = claims
        if claims[0] or claims[1]:
            self.checks.append("identitydrift")

    # ── the reuse and a remote pass ──
    def verdict_of(self, gate: str, checks: List[str]) -> reuse.Verdict:
        return reuse.Verdict(self.head, self.base, gate, self.baseline, self.env.get("PREPUSH_SKIP", ""), checks,
                             self.paths)

    def short_tree(self) -> str:
        return self.repo.git_out("rev-parse", "--short", f"{self.head}^{{tree}}").strip()

    def reuse_dir(self) -> str:
        return self.env.get("PREPUSH_REUSE_DIR", f"{self.env.get('HOME', '')}/.cache/kinowo-prepush")

    def passed_before(self, key: Optional[str]) -> Optional[str]:
        path = f"{self.reuse_dir()}/{key}"
        return self.files.read_text_or(path, "").rstrip("\n") if key and self.files.is_file(path) else None

    def reused(self) -> Optional[str]:
        """The reuse key of this run; Ended(0) when a pass answers for it."""
        one = len(self.push.ranges) == 1 and not self.env.get("PREPUSH_NO_REUSE")
        if one and self.env.get("PREPUSH_REUSE_FAST") and not self.push.fast_only:
            fast = pushed.fast_select(self.repo, self.plan, self.checks, self.paths, self.head)
            when = self.passed_before(reuse.key(self.repo, self.files, self.hook, self.verdict_of("fast-only", fast)))
            if when is not None:
                self.say.log(f"the waiting batch's fast check passed for tree {self.short_tree()} on this base {when}: "
                             "reused (each change was checked alone before it joined, and this check covered the "
                             "combined tree)", True)
                raise Ended(0)
        self.remote_passed()
        if not one:
            return None
        key = reuse.key(self.repo, self.files, self.hook, self.verdict_of(self.gate_state, self.checks))
        when = self.passed_before(key)
        if when is not None:
            self.say.log(f"same tree {self.short_tree()}, base, hook and red-gate state as a push that passed {when}: "
                         f"{' '.join(self.checks)}reused, not run again (PREPUSH_NO_REUSE=1 runs them)", True)
            raise Ended(0)
        return key

    def remote_passed(self) -> None:
        run = self.env.get("PREPUSH_REMOTE_RUN", "")
        if not run or len(self.push.ranges) != 1 or not self.push.to_main:
            return
        if reuse.remote_pass(self.repo, run, self.head, float(self.env.get("PREPUSH_GH_SECONDS", "15"))):
            self.say.log(f"the checks passed in CI for {self.head[:10]} (precommit-check.yml run {run}, confirmed with "
                         "GitHub): not run again here", True)
            raise Ended(0)
        self.say.warn(f"PREPUSH_REMOTE_RUN={run} does not vouch for {self.head[:10]} (GitHub: not a successful "
                      "precommit-check.yml run of it): every check runs here")

    # ── running them ──
    def place(self) -> str:
        """The tree the checks run in (THE PUSHED COMMITS ARE JUDGED)."""
        sbt_asked = sbt_requested(self.checks, self.skipped("sbt"))
        why, client = where.isolation(self.repo, self.say, self.head, self.paths, sbt_asked)
        self.state.update(placed_state(self.checks, why, client))
        if not why:
            return self.repo.cwd
        self.tree = self.made(where.temporary_tree(self.repo, self.say, self.tmp, self.head, why))
        return self.tree

    @staticmethod
    def made(tree: Optional[str]) -> str:
        """The temporary tree, or the run ended (where said why)."""
        if tree is None:
            raise Ended(1)
        return tree

    def check_state(self) -> None:
        p = self.push
        self.state.update({
            "root": self.repo.cwd, "tmp": self.tmp, "head_sha": self.head, "base_sha": self.base,
            "base_commit": self.base_commit, "changed": "\n".join(self.paths), "drift_changed": "\n".join(self.drift),
            "ranges": p.ranges, "to_main": "1" if p.to_main else "0", "checks_only": "1" if p.checks_only else "",
            "fast_only": "1" if p.fast_only else "", "verify_only": "1" if p.verify_only else "",
            "checks": "\n".join(self.checks), "gate_state": self.gate_state, "baseline": self.baseline,
            "tree": self.tree or ""})

    def hold_split(self) -> None:
        """THE JOB'S SPLIT IS THIS RUN'S ALONE: kept in the checks' state, never exported to what they run."""
        for name in SPLIT_VARIABLES:
            if name in self.env:
                self.state[name] = self.env.pop(name)

    def keep_measures(self) -> None:
        """The checks' shared per-file measures (steps.measure_cache_dir): naming_lint and design_check each measured every
        Python module again (9 s each), pyquality and nosync the whole tree; a hit costs a pickle read. Entries a fortnight old go."""
        common = self.repo.git_out("rev-parse", "--path-format=absolute", "--git-common-dir").strip()
        kept = steps.measure_cache_dir(common, self.env)
        if kept:
            self.env[steps.MEASURE_CACHE] = kept
            if self.files.is_dir(kept):
                machine.status(["find", kept, "-type", "f", "-mtime", f"+{steps.STALE_MEASURE_DAYS}", "-delete"], cwd=self.repo.cwd, env=self.env)

    def run_checks(self, key: Optional[str]) -> int:
        cwd = self.place()
        self.keep_measures()
        self.check_state()
        self.starter.cwd = cwd
        loop = self.check_loop(cwd)
        self.say.log(steps.run_banner(self.checks, self.paths))
        running.run_all(loop, self.checks, self.env.get("PREPUSH_SKIP", "").split())
        return self.verdict(loop, key)

    def check_loop(self, cwd: str) -> running.Loop:
        """What the check loop runs with: the stall watchdog (this hook's own, else the checkout's) and the baseline's text."""
        watch = f"{os.path.realpath(f'{os.path.dirname(self.hook)}/..')}/stall-watch"
        return running.Loop(self.starter, self.say, self.files, cwd, self.env, self.tmp,
                            watch if self.files.is_file(watch) else f"{self.repo.cwd}/scripts/stall-watch",
                            self.env.get("PREPUSH_STALL_SECONDS", "1200"),
                            self.files.read_text_or(self.baseline, "") if self.baseline else "", self.base_commit,
                            self.temp_roots())

    def temp_roots(self) -> List[str]:
        tmpdir = self.env.get("TMPDIR", "")
        return [self.tmp.rsplit("/", 1)[0] + "/", (tmpdir[:-1] if tmpdir.endswith("/") else tmpdir) + "/" if tmpdir
                else ""]

    def seconds(self) -> int:
        return int(machine.monotonic() - self.started)

    def verdict(self, loop: running.Loop, key: Optional[str]) -> int:
        self.failed_checks = list(loop.failed)
        seconds = self.seconds()
        status = steps.blocked_status(loop.failed, loop.stalled)
        if status:
            return self.blocked(loop.failed, seconds, status)
        return self.cleared(loop, key, seconds)

    def blocked(self, failed: Sequence[str], seconds: int, status: int) -> int:
        for note in steps.blocked_notes(failed, seconds, self.baseline_note):
            self.say.warn(note)
        self.keep_tmp = True
        return status

    def cleared(self, loop: running.Loop, key: Optional[str], seconds: int) -> int:
        self.store(key)
        self.say.log(steps.clear_note(loop.known, seconds))
        self.long_run_warning()
        return 0

    def store(self, key: Optional[str]) -> None:
        if key:
            self.record_pass(self.reuse_dir(), key)

    def record_pass(self, folder: str, key: str) -> None:
        """This pass kept under `key` (stamped with the time and the head), and passes older than 14 days dropped."""
        if machine.output(["mkdir", "-p", folder])[0] != 0:
            return
        when = machine.output(["date", "-u", "+%Y-%m-%dT%H:%MZ"])[1].strip()
        self.files.replace_text(f"{folder}/{key}", f"{when} ({self.head[:9]})\n")
        machine.output(["find", folder, "-type", "f", "-mtime", "+14", "-delete"])

    def long_run_warning(self) -> None:
        note = steps.long_run_note(self.args, self.seconds(), int(self.env.get("PREPUSH_LONG_SECONDS", "300")))
        if note:
            self.say.warn(note)

    def go(self) -> int:
        self.push = self.read_push()
        self.nothing_pushed()
        self.gate()
        self.read_changed()
        self.read_baseline()
        self.select()
        following = steps.next_after_selection(self.env.get("PREPUSH_LIST"), self.checks, self.push.fast_only)
        if following is steps.Next.LIST_CHECKS:
            return self.list_checks()
        if following is steps.Next.NOTHING_TO_RUN:
            return 0
        return self.run_selected()

    def list_checks(self) -> int:
        self.say.raw("".join(c + "\n" for c in self.checks if c), False)
        return 0

    def run_selected(self) -> int:
        self.hold_split()
        return self.run_checks(self.reused())

    def finish(self, at_start: str) -> None:
        where.on_exit(self.repo, self.say, self.tree, "identity" in self.checks, at_start)
        if self.temporary_left():
            machine.output(["rm", "-rf", self.tmp])

    def temporary_left(self) -> bool:
        return bool(self.tmp) and not self.keep_tmp


def main(hook: str, args: List[str], env: MutableMapping[str, str], stdin: IO[str], out: IO[str],
         err: IO[str]) -> int:
    taken = pushed.option_mode(args, env, err, running.Processes.names)
    if taken is None:
        return 64
    args = taken
    for name in GIT_VARIABLES:
        env.pop(name, None)
    code, root = machine.output(["git", "rev-parse", "--show-toplevel"], env=env)
    if code != 0 or not root.strip():
        return 1
    repo, say = Repo(root.strip(), env, Files(LocalDisk(), root.strip())), Terminal(out, err)
    env.pop("PREPUSH_DELEGATED_FROM", None)
    at_start = where.keep_hooks_path_relative(repo, say)
    where.root_warning(repo, say, hook)
    for signum in (signal.SIGTERM, signal.SIGINT, signal.SIGHUP):
        signal.signal(signum, ended_by)
    run = Run(hook, args, repo, say, stdin)
    try:
        return run.report_gate(run.go())
    except Ended as ended:
        return run.report_gate(ended.code)
    finally:
        run.finish(at_start)
