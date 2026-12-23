#!/usr/bin/env python3
"""ANY sbt COMMAND OVER A CACHED RECORDING, ON CI: .github/workflows/identity-run.yml at a commit of yours, off the laptop
(the user's rule, 2026-10-21: measurements, ablations, simulations and replay sweeps run on CI). The CI twin of
a local `scripts/it-local.sh 'worker/IntegrationTest/runMain …'` over a laid recording.

  scripts/identity-ci-run [--recording RUN|prod-latest] [--countries pl,de] [--head REF] [--heap 8g] [--out DIR] [--no-wait]
                          [--command '<sbt command>' ...] [-- '<sbt command>']

  SIDE BY SIDE, a movies-measure job each (scripts/ci/identity_run_shards.py): a command naming {cc} runs once per
  country, and each command (every --command, and the one after --) in a job of its own -- so two countries' commands
  that name their own files (no {cc}) go as two --command, never one `a; b` sbt line, which runs them one after the
  other (run 42370669779: 28 min in a row). Every job's output is laid into the one --out directory.

  the command's placeholders: {cc} the country (the command runs once per country when it names it, else once),
  {fixtures} the laid pair's test/resources/fixtures, {corpus} its corpus/, {out} what comes back (per country with {cc})
  e.g. scripts/identity-ci-run --recording 528 --countries pl,de -- \\
         'worker/IntegrationTest/runMain integration.IdentityResolveDump --out {out} --full {cc} --corpus-dir {corpus} --fixtures {fixtures}'
  no --recording: any sbt target at the commit, nothing laid (e.g. -- 'worker/testOnly deploy.*' or -- 'Test/compile')
  --head     the commit run (default HEAD; uncommitted changes are NOT run). Pushed as measure/<user>/<sha>-<rand>, deleted
             by `agentctl cleanup` once the run has finished (at once when no run can exist)
  --out      where the `identity-run` artifact lands (default target/identity-ci-run/<run>)
  --no-wait  dispatch, print the run, exit; fetch later with  gh run download <run> -p 'identity-run*' -D DIR (a
             directory a job; laid as one by this tool's collect)

Typical wall time: ~3 min of setup (recording download, sbt) plus the longest job's command. Exit: the run's own (0 success, 1 not),
2 when it could not be made."""
from __future__ import annotations

import os
import re
import signal
import sys
from dataclasses import dataclass, field
from typing import Dict, List, Mapping, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from identity_tooling.ci import identity_dispatch  # noqa: E402
import ci_wait  # noqa: E402
from cli import tool_cli  # noqa: E402
from seams.tool_clock import Clock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402
from processes import tool_shell  # noqa: E402

TOOL = "identity-ci-run"
WORKFLOW = "identity-run.yml"


class Die(Exception):
    """The tool could not do its work: said, exit 2. `keeps_branch`: a run may still start on the pushed branch."""

    def __init__(self, message: str, keeps_branch: bool = False) -> None:
        super().__init__(message)
        self.keeps_branch = keeps_branch


def branch_is_ours_to_delete(error: BaseException) -> bool:
    """Every failure but one deletes the pushed branch: only a dispatch GitHub accepted whose run is not (yet) found may
    still start a run on it."""
    return not (isinstance(error, Die) and error.keeps_branch)


class UsageError(Exception):
    pass


@dataclass
class Options:
    recording: str = ""
    countries: str = "pl,de,uk,us,es"
    head: str = "HEAD"
    heap: str = "8g"
    out: str = ""
    no_wait: bool = False
    commands: List[str] = field(default_factory=lambda: [])


VALUED = {"--recording": "recording", "--countries": "countries", "--country": "countries", "--head": "head",
          "--heap": "heap", "--out": "out"}


def parse(argv: List[str]) -> Optional[Options]:
    """The options, or None for --help (printed)."""
    o, rest = Options(), list(argv)
    while rest:
        arg = rest.pop(0)
        if arg == "--":
            o.commands += [" ".join(rest)] if rest else []
            break
        if not take(o, arg, rest):
            return None
    if not o.commands:
        raise UsageError("no command: put the sbt command after -- (or --command, one a job)")
    return o


def take(o: Options, arg: str, rest: List[str]) -> bool:
    """One flag (and its value, off `rest`) into `o`; False for --help, printed."""
    if arg in ("-h", "--help"):
        print(__doc__)
        return False
    if arg == "--no-wait":
        o.no_wait = True
        return True
    if arg not in VALUED and arg != "--command":
        raise UsageError(f"unknown argument: {arg} (the command goes after --)")
    if not rest:
        raise UsageError(f"{arg} needs a value")
    value = rest.pop(0)
    if arg == "--command":
        o.commands.append(value)
    else:
        setattr(o, VALUED[arg], value)
    return True


say = tool_cli.say_as(TOOL)


def collect(files: Files, jobs: str, out: str) -> bool:
    """identity-run.yml's jobs each upload an identity-run-<shard> artifact (gh run download --pattern puts each in a
    directory of its own): laid into one `out`, the one-job run's layout again. Whether there was any."""
    files.make_directories(out)
    found = False
    for name in files.list(jobs):
        artifact = os.path.join(jobs, name)
        if name.startswith("identity-run") and files.is_dir(artifact):
            files.copy_tree(artifact, out)
            found = True
    return found


def exit_code(conclusion: str) -> int:
    """The tool's exit: the run's own, 0 for a success."""
    return 0 if conclusion == "success" else 1


def check_recording(recording: str) -> None:
    """A recording is empty (none laid), or a run id."""
    if recording and not re.fullmatch(r"[0-9]+", recording):
        raise UsageError(f"--recording takes a run id or prod-latest, not {recording}")


def laid_into(out: str, top: str, run: str) -> str:
    """Where the artifacts land: `--out`, else <checkout>/target/identity-ci-run/<run>."""
    return out or os.path.join(top, "target", TOOL, run)


class CiRun:
    def __init__(self, o: Options, env: Mapping[str, str], runner: tool_process.Runner, files: Files,
                 clock: Clock) -> None:
        self.o, self.env, self.runner, self.files, self.clock = o, env, runner, files, clock
        self.gh_timeout = float(env.get("IDENTITY_CI_RUN_GH_TIMEOUT") or 90)
        wired = identity_dispatch.MeasureWiring(runner, env, files, clock, self.gh_timeout, files.base)
        self.github, self.git, self.ci = wired.github, wired.git, wired.ci
        self.remote = env.get("IDENTITY_MEASURE_REMOTE") or "origin"
        self.branch = ""

    def main(self) -> int:
        self.resolve_recording()
        commit = self.commit()
        run = self.dispatched(commit, self.pushed(commit))
        if self.o.no_wait:
            print(run)
            return 0
        conclusion = self.awaited(run)
        say(f"run {run}: {conclusion}")
        self.lay(run)
        return exit_code(conclusion)

    def awaited(self, run: str) -> str:
        """The run's conclusion, waited for; the tool dies when it gave none in time."""
        minutes = int(self.env.get("IDENTITY_CI_RUN_TIMEOUT_MINUTES") or 660)
        conclusion = ci_wait.wait_for_run(
            run, minutes * 60, int(self.env.get("IDENTITY_CI_RUN_POLL") or 30),
            ci_wait.gh_runner(self.runner, self.env), self.clock, self.env)
        if conclusion is None:
            raise Die(f"run {run} gave no conclusion in time")
        return conclusion

    def resolve_recording(self) -> None:
        """prod-latest: the freshest complete nightly recording, resolved once, by the first country's marker."""
        if self.o.recording == "prod-latest":
            self.o.recording = self.prod_latest()
            say(f"--recording prod-latest is run {self.o.recording}")
        check_recording(self.o.recording)

    def prod_latest(self) -> str:
        done = tool_shell.tool_capture(self.runner, self.env, tool_shell.CONVENTIONS, "prod-latest-run",
                                       [self.o.countries.split(",")[0]])
        if done.code != 0:
            raise Die("")
        return done.stdout.strip()

    def commit(self) -> str:
        commit = (self.git.out("rev-parse", "--verify", "-q", f"{self.o.head}^{{commit}}", quiet=True) or "").strip()
        if not commit:
            raise Die(f"no commit {self.o.head}")
        if self.o.head == "HEAD" and (self.git.out("status", "--porcelain", "--untracked-files=no", quiet=True) or ""):
            say(f"WARNING: uncommitted changes are not run -- only {commit}")
        return commit

    def pushed(self, commit: str) -> str:
        """The commit, or -- its workflows lacking identity-run.yml -- main's .github/ and scripts/ci/ laid over it."""
        if self.git.ok("cat-file", "-e", f"{commit}:.github/workflows/{WORKFLOW}", quiet=True):
            return commit
        try:
            push = self.ci.main_ci_fetched_over(self.remote, commit, "measure")
        except identity_dispatch.DispatchFailed as e:
            raise Die(str(e)) from None
        say(f"{commit} predates {WORKFLOW}: running it under {self.remote}/main's .github/ and scripts/ci/ ({push})")
        return push

    def dispatched(self, commit: str, push: str) -> str:
        """The branch is ours to delete until a run of it is found: a failure where no run can exist -- a push the
        remote rejects, a refused dispatch, an interrupt, a SIGTERM (main turns it into an exit) -- deletes it, so none
        strands a measure/ branch on the remote. An accepted dispatch whose run is not found keeps it (a slow run would
        start on a deleted branch): the error names it."""
        self.branch = self.ci.branch(commit)
        try:
            run = self.pushed_and_dispatched(commit, push)
        except BaseException as e:
            if branch_is_ours_to_delete(e):
                self.delete_branch()
            raise
        url = (self.github.read(["run", "view", run, "--json", "url", "--jq", ".url"], self.gh_timeout, quiet=True)
               or "").strip()
        say(f"run {url or run} (`agentctl cleanup` deletes {self.branch} once it has finished)")
        return run

    def pushed_and_dispatched(self, commit: str, push: str) -> str:
        error = self.ci.push(self.remote, push, self.branch)  # one measure/ push at a time on this machine
        if error is not None:
            raise Die(f"could not push {self.branch}: {error}")
        say(f"pushed {self.branch}")
        inputs = ["-f", f"recording={self.o.recording}", "-f", f"countries={self.o.countries}",
                  "-f", f"command={chr(10).join(self.o.commands)}", "-f", f"heap={self.o.heap}"]
        try:
            return self.ci.dispatch(WORKFLOW, self.branch, push, f"{TOOL} {commit[:9]}", inputs)
        except identity_dispatch.DispatchFailed as e:
            raise Die(str(e), keeps_branch=e.run_may_exist) from None

    def delete_branch(self) -> None:
        """Asked twice; said when the remote still holds it (a stray branch is for its owner to delete)."""
        command = ["push", "-q", self.remote, "--delete", f"refs/heads/{self.branch}"]
        if not (self.git.ok(*command, timeout=120, quiet=True) or self.git.ok(*command, timeout=120, quiet=True)):
            say(f"could not delete {self.branch}: git push {self.remote} --delete {self.branch}")

    def lay(self, run: str) -> None:
        top = (self.git.out("rev-parse", "--show-toplevel", quiet=True) or self.files.base).strip()
        out = laid_into(self.o.out, top, run)
        with self.files.scratch(f"{TOOL}.") as jobs:
            self.downloaded(run, jobs)
            if not collect(self.files, jobs, out):
                raise Die(f"run {run} left no identity-run artifact")
        say(f"output in {out}")

    def downloaded(self, run: str, jobs: str) -> None:
        if not tool_shell.download_run(self.runner, self.env, self.gh_timeout, run, "identity-run*", jobs):
            raise Die(f"could not download run {run}'s identity-run artifacts")


def main(argv: List[str], env: Dict[str, str], files: Files) -> int:
    try:
        o = parse(argv)
        if o is None:
            return 0
        signal.signal(signal.SIGTERM, lambda signum, frame: sys.exit(128 + signum))  # unwinds, so the branch is deleted
        return CiRun(o, env, tool_process.SubprocessRunner(), files, machine).main()
    except UsageError as e:
        say(str(e))
        say(f"see {TOOL} --help")
        return 2
    except Die as e:
        if str(e):
            say(str(e))
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment()), Files.here()))
