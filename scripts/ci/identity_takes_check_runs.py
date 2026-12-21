"""The sbt runs of the identity takes check (identity_takes_check.py), each in a checkout: the RESOLVE (its decisions),
the FINAL TAKES (the unmatched-cluster ratchet replaying the model and the agreement stage over the checked-in capture,
its lookups the capture lacks read as UNKNOWN and listed: --measure), and THE CORPUS SHAPE (the specs' findings files,
their exit no verdict: a finding fails the specs themselves). A checkout from before a resolve or ratchet was a tool (a
base, often) runs it as the spec it was; one from before --countries replays every capture.

The base is resolved in a worktree of its own beside the checkout (the row overwrote tracked corpus fixtures with the
recording), seeded with the head's compiled classes so zinc compiles only what differs. A final-takes replay runs in the
BACKGROUND, in a checkout of its own (two sbt runs in one checkout compile into one target), beside the session."""
from __future__ import annotations

import os
import re
import threading
from typing import Callable, List, Mapping, Tuple

import identity_takes_check_context as ctx_module
from identity_tooling.ci import identity_jvm
import tool_process

Context = ctx_module.Context
RESOLVE_TOOL = "worker/src/it/scala/IdentityResolveDump.scala"
RATCHET_TOOL = "worker/src/test/scala/scripts/UnmatchedClustersRatchet.scala"
# One line, no quote inside: IntegrationToolCommandLinesSpec parses every runMain the scripts type against the tool's own
RESOLVE = "worker/IntegrationTest/runMain integration.IdentityResolveDump --out {out} --full {cc} --corpus-dir {corpus} --fixtures {fixtures}"
# the cold start's in-between values, written beside the takes by a ratchet that has the `--transient` flag (a base from
# before it writes none: its side is "not judged", identity_measure.py)
TRANSIENT = "ratchet-transient.tsv"
SHOWN = re.compile(r"\[full-|error|Total time")


def traced(ctx: Context, tool_source: str, trace: str) -> str:
    """` --trace <file>` when the tool takes one (a base from before it does not) and a file is named."""
    return f" --trace {trace}" if trace and '"trace"' in ctx.files.read_text_or(tool_source, "", "replace") else ""


def corpus(ctx: Context) -> str:
    return ctx.fixtures("corpus")


def resolve_invocation(ctx: Context, checkout: str, out: str, trace: str) -> Tuple[str, Mapping[str, str]]:
    """The sbt command and environment of a checkout's resolve: its own tool when it has one, else the integration spec."""
    if ctx.files.is_file(os.path.join(checkout, RESOLVE_TOOL)):
        return (RESOLVE.format(out=out, cc=ctx.cc, corpus=corpus(ctx), fixtures=ctx.fixtures())
                + traced(ctx, os.path.join(checkout, RESOLVE_TOOL), trace), dict(ctx.env))
    return ("worker/IntegrationTest/testOnly integration.IdentityResolveDumpIntegrationSpec",
            ctx.with_env({"KINOWO_IDENTITY_DUMP": out, "KINOWO_IDENTITY_FULL": ctx.cc,
                          "KINOWO_IDENTITY_CORPUS_DIR": corpus(ctx), "KINOWO_FIXTURE_ROOT": ctx.fixtures()}))


def dump(ctx: Context, checkout: str, out: str, trace: str = "") -> bool:
    """The resolve of one checkout over the recording: its exit and its decisions both say it ran."""
    heap = ctx.setting("HEAP", "6g")
    log = out + ".log"
    command, env = resolve_invocation(ctx, checkout, out, trace)
    crash = out + ".hs_err.log"
    status = ctx.runner.run(tool_process.Command(
        ctx.sbt(f"-J-Xmx{heap}", *identity_jvm.crash_report_options(crash), command), env, log=log, cwd=checkout))
    show(ctx, log, SHOWN)
    if status != 0:
        ctx.say(resolve_failed(ctx.label, status, log, crash, ctx.files.read_text_or(crash, "", "replace")))
        return False
    return ctx_module.nonempty(ctx.files, os.path.join(out, f"decisions-{ctx.cc}.jsonl"))


def resolve_failed(label: str, status: int, log: str, crash: str, crash_text: str) -> str:
    """The warning of a resolve that failed, led by where the JVM died when it crashed in HotSpot (its report `crash`)."""
    died = identity_jvm.crash_summary(crash_text)
    crashed = f"::warning::{label}: the JVM crashed (exit {status}) {died}; report: {crash}\n" if died else ""
    return f"{crashed}::warning::{label}: the resolve exited {status} (its log: {log})"


def show(ctx: Context, log: str, pattern: "re.Pattern[str]") -> None:
    for line in ctx.files.read_text_or(log, "", "replace").splitlines():
        if pattern.search(line):
            ctx.say(line)


def ratchet_scope(source: str, cc: str) -> str:
    """The flags the ratchet tool's own source says it takes (a base from before one lacks it)."""
    return (f" --countries {cc}" if '"countries"' in source else "") + (" --transient" if '"transient"' in source else "")


def ratchet(ctx: Context, checkout: str, out_file: str, trace: str, say: Callable[[str], None]) -> bool:
    """The final takes replayed in <checkout>, copied to <out_file> (its capture gaps beside it): whether they were."""
    target = os.path.join(checkout, "target/identity-unmatched")
    clear_outputs(ctx, target)
    ctx.files.make_directories(os.path.dirname(out_file))
    if not measured(ctx, checkout, out_file, trace, say):
        return False
    return copied_outputs(ctx, target, out_file)


def clear_outputs(ctx: Context, target: str) -> None:
    """Remove what an earlier ratchet run left under `target`."""
    for name in ("ratchet-takes.tsv", "capture-gaps.tsv", TRANSIENT):
        ctx.files.remove(os.path.join(target, name))


def copied_outputs(ctx: Context, target: str, out_file: str) -> bool:
    """The capture gaps and transient copied beside `out_file`, then the takes to it: whether the takes were."""
    for name in ("capture-gaps.tsv", TRANSIENT):
        copy(ctx, os.path.join(target, name), os.path.join(os.path.dirname(out_file), name))
    return copy(ctx, os.path.join(target, "ratchet-takes.tsv"), out_file)


def ratchet_warning(label: str, status: int, log: str) -> str:
    """What to say of the ratchet's exit status ("" when it was 0)."""
    return f"::warning::{label}: the ratchet exited {status} ({log})" if status != 0 else ""


def measured(ctx: Context, checkout: str, out_file: str, trace: str, say: Callable[[str], None]) -> bool:
    """The checkout's ratchet run over the takes: its own tool when it has one (False, said, when it failed), else the spec."""
    tool = os.path.join(checkout, RATCHET_TOOL)
    heap = ctx.setting("TAKES_RATCHET_HEAP", "3g")
    log = out_file + ".log"
    if not ctx.files.is_file(tool):
        ctx.runner.run(tool_process.Command(["sbt", f"-J-Xmx{heap}", "worker/Test/testOnly services.identity.UnmatchedClustersRatchetSpec"],
                                            ctx.with_env({"KINOWO_RATCHET_CAPTURE_GAPS_UNKNOWN": "1"}), log=log, cwd=checkout))
        return True
    scope = ratchet_scope(ctx.files.read_text_or(tool, "", "replace"), ctx.cc) + traced(ctx, tool, trace)
    # unforked, whatever the base's build says: a forked tool in worker/ misses the repo-relative judgements (run 195)
    status = ctx.runner.run(tool_process.Command(
        ["sbt", f"-J-Xmx{heap}", "set worker / Test / run / fork := false", "set worker / Test / runMain / fork := false",
         f"worker/Test/runMain scripts.UnmatchedClustersRatchet --measure --out target/identity-unmatched{scope}"],
        ctx.env, log=log, cwd=checkout))
    warning = ratchet_warning(ctx.label, status, log)
    if warning:
        say(warning)
    return status == 0


def shape_found(ctx: Context, checkout: str, out: str) -> bool:
    """The findings a shape run in <checkout> wrote, copied into <out>: whether there were any."""
    ctx.files.make_directories(out)
    found = findings(ctx, checkout)
    for path in found:
        ctx.files.copy_file(path, os.path.join(out, os.path.basename(path)))
    return bool(found)


def findings(ctx: Context, checkout: str) -> List[str]:
    return sorted(files_named(ctx, os.path.join(checkout, "target/convergence-diagnostics"),
                              f"corpus-shape-recorded-{ctx.cc}-", ".txt"))


def files_named(ctx: Context, directory: str, prefix: str, suffix: str) -> List[str]:
    """The files of <directory> named <prefix>*<suffix>, as paths; none when it is no directory."""
    listed = ctx.files.list(directory) if ctx.files.is_dir(directory) else []
    return [os.path.join(directory, name) for name in listed if name.startswith(prefix) and name.endswith(suffix)]


def shape_run(ctx: Context, checkout: str, out: str) -> bool:
    for path in findings(ctx, checkout):
        ctx.files.remove(path)
    ctx.files.make_directories(out)
    ctx.runner.run(tool_process.Command(
        ctx.sbt(f"-J-Xmx{ctx.setting('HEAP', '6g')}", ctx.env.get("SHAPE_COMMAND", "")),
        ctx.with_env({"KINOWO_IDENTITY_CORPUS_DIR": corpus(ctx)}), log=out + ".log", cwd=checkout))
    return shape_found(ctx, checkout, out)


def checkout(ctx: Context, directory: str, sha: str) -> bool:
    """<sha> checked out in a worktree at <directory>, once, seeded with the head's compiled classes and zinc state
    (the sbt-target-cache's paths: classes and analysis, no jars)."""
    if ctx.files.is_dir(directory):
        return True
    if not ctx.git.ok("worktree", "add", "-q", "--detach", directory, sha):
        return False
    targets = ["project/target", "project/project/target"] + [
        os.path.join(module, "target", scala) for module in sorted(ctx.files.list(ctx.here))
        for scala in compiled_in(ctx, os.path.join(ctx.here, module, "target"))]
    for relative in targets:
        source = os.path.join(ctx.here, relative)
        if ctx.files.is_dir(source):
            ctx.files.copy_tree(source, os.path.join(directory, relative))
    return True


def compiled_in(ctx: Context, target: str) -> List[str]:
    """The `scala-*` directories of a module's target; none when it has no target."""
    return sorted(n for n in ctx.files.list(target) if n.startswith("scala-")) if ctx.files.is_dir(target) else []


def copy_captures(ctx: Context, directory: str) -> None:
    """The head's capture copied into another checkout: a base's final takes read the head's capture, one input."""
    target = os.path.join(directory, "test/resources/fixtures/identity-unmatched")
    if not ctx.files.is_dir(target):
        return
    for path in [*files_named(ctx, ctx.fixtures("identity-unmatched"), "", ".json.gz"),
                 *files_named(ctx, ctx.fixtures("identity-unmatched"), "", ".inputs")]:
        ctx.files.copy_file(path, os.path.join(target, os.path.basename(path)))


def copy(ctx: Context, source: str, dest: str) -> bool:
    try:
        ctx.files.copy_file(source, dest)
    except OSError:
        return False
    return True


class Replay:
    """A final-takes replay in the background: its lines kept to be said when it is waited for."""

    def __init__(self, ctx: Context, directory: str, out_file: str, trace: str) -> None:
        self.lines: List[str] = []
        self.ok = False  # until the replay's own answer lands
        self.started = ctx.clock()
        self.thread = threading.Thread(target=self._run, args=(ctx, directory, out_file, trace), daemon=True)
        self.thread.start()

    def _run(self, ctx: Context, directory: str, out_file: str, trace: str) -> None:
        self.ok = ratchet(ctx, directory, out_file, trace, self.lines.append)

    def finish(self, ctx: Context) -> bool:
        self.thread.join()
        for line in self.lines:
            ctx.say(line)
        return bool(self.ok)
