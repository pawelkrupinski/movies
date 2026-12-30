"""THE SBT CHECK (scripts/hooks/pre-push's header: `sbt`): a new repo-reading spec needs its lint-registry row, and
its row selects it for every path it reads; then ONE sbt run -- the test configs the push compiles, the lint specs its
paths select (the GitOps-reading ones once infra/bin/fetch-gitops has put the manifests here: the fetch failing
BLOCKS), local-tests.txt's `basic` set (`fast` for --fast-only), --verify-only's unit tests narrowed to what the
combined change reaches, the coupling report and the quality report -- through the checkout's kept server
(scripts/sbt-warm) when there is one, else `sbt -batch`; then the coupling and quality ratchets and the design rules
over their rows. Run as a light check (pre_push_checks.Processes); its lines are the shell hook's."""
from __future__ import annotations

import re
from fnmatch import fnmatchcase
from typing import Dict, List, Optional, Sequence, Tuple

from pre_push_hook.checks.pre_push_area import (fetched, impact_all, last_line, local_test_lines, need_jvm, nonempty, selected, selection, summary,
                           test_impact)
from pre_push_hook.checks.pre_push_check import Check, PYTHON_FIX, STDERR, tail, worst

SPEC_OR_REGISTRY = re.compile(r"(/src/test/scala/.*Spec\.scala|^scripts/hooks/lint-registry\.tsv)$")
EVERY_ROW = re.compile(r"^scripts/(hooks/lint-registry\.tsv|hooks/pre-push|ci/lint_registry_reads\.py)$")
SPEC = re.compile(r"^([^/]+)/src/test/scala/(.*Spec)\.scala$")
LINT_MODULES = ("http", "common", "scrapers", "repochecks", "worker", "web")
COUPLING_FILES = ("coupling.rows", "coupling.edges", "coupling.fanouts", "coupling.collaborators")


def unregistered(c: Check) -> bool:
    """A NEW REPO-READING SPEC NEEDS ITS LINT-REGISTRY ROW (Tool self-tests #158, #166); True when one has none (said)
    or the lookup failed."""
    code, out = c.answer([f"{c.hook.rsplit('/', 1)[0]}/lint-registry-missing"])
    if code != 0:
        return True
    for spec in out.split():
        # scalatest's failing-test line shape (`- <name> *** FAILED ***`): agentctl's refusal names the spec from it
        c.say.warn(f"- {spec} has no lint-registry row: add one to scripts/hooks/lint-registry.tsv (its header has the "
                   "format) *** FAILED ***")
    return bool(out.split())


def unselected_reads(c: Check) -> bool:
    """...AND ITS ROW SELECTS IT FOR EVERY PATH IT READS (Tool self-tests #194): over every row on a push of the
    registry or its readers (~1 s), over the pushed specs' rows else; True when a read is unselected (said) or the
    check failed."""
    changed = c.changed()
    if not any(SPEC_OR_REGISTRY.search(p) for p in changed) or not c.holds("-f", "scripts/ci/lint_registry_reads.py"):
        return False
    only = [] if any(EVERY_ROW.search(p) for p in changed) else \
        ["--only", *(f"{m.group(1)}:{m.group(2)}".replace("/", ".") for m in map(SPEC.match, changed) if m)]
    code, misses = c.answer(["python3", "scripts/ci/lint_registry_reads.py", *only])
    if code != 0:
        return True
    for miss in nonempty(misses.rstrip("\n")):
        spec, _, line = miss.partition("\t")
        c.say.warn(f"- {spec} reads {line}, which its lint-registry row does not select: add the path's glob to its row "
                   "*** FAILED ***")
    return bool(misses.strip("\n"))


def traced_reads(c: Check) -> bool:
    """...AND, RUN, OPENS NOTHING ITS ROW DOES NOT SELECT (scripts/ci/spec_reads_guard.py): the registered specs whose source
    the push changes are traced by their access times (~10-20 s a spec, none when no registered spec changed), after the
    sbt run has compiled them, under a governor ticket; True when one opened a path its row misses (said) or the
    check failed."""
    if not c.holds("-f", "scripts/ci/spec_reads_guard.py"):
        return False
    return c.run([f"{c.text('root')}/scripts/gov-run", "--job", "spec-reads", "--mem", "3", "--",
                  "python3", "-B", "scripts/ci/spec_reads_guard.py", *c.changed()], out=STDERR) != 0


def fetch_gitops(c: Check) -> bool:
    """The specs reading the GitOps manifests join the lints once infra/bin/fetch-gitops has put them in this checkout
    (PREPUSH_GITOPS=1 from here on); False when the fetch failed: the manifests are STALE and the push BLOCKED (said),
    the specs needing them left out, the rest still run for their verdicts."""
    if selected(c, "--reads-gitops", c.changed()) != 0 or skipped(c, "lintspecs") \
            or not c.holds("-x", "infra/bin/fetch-gitops"):
        return True
    if fetched(c, c.tmp("fetch-gitops.log")):
        c.repo.env["PREPUSH_GITOPS"] = "1"
        return True
    c.shown(tail(["    " + line for line in c.log_text(c.tmp("fetch-gitops.log"))], 8))
    c.say.warn("GitOps manifests STALE: infra/bin/fetch-gitops could not fetch movies-gitops main, so the push is "
               "BLOCKED. Fix: the network to github.com, then push again (or PREPUSH_SKIP=lintspecs, named in your "
               "report).")
    return False


def lint_lines(lints: List[str]) -> List[str]:
    """A module none of whose rows the push selects runs none: a bare `testOnly` would run its every test."""
    out: List[str] = []
    for module in LINT_MODULES:
        named = [line[len(module) + 1:] for line in lints if line.startswith(f"{module}:")]
        if named:
            out.append(f"{module}/Test/testOnly {' '.join(named)}")
    return out


TEST_ONLY = re.compile(r"^([^/ ]+)/(?:Test/)?testOnly ([^-].*)$")


def folded(lines: Sequence[str], named: Sequence[str]) -> List[str]:
    """THE LINT LINES FOLDED INTO THE BASIC SET'S: a module's lint specs join the basic set's `<module>/testOnly` line,
    less those its patterns already select, so no spec runs twice and the module forks one test JVM, not two (the
    basic set's `repochecks/testOnly deploy.*` ran every selected deploy lint a second time, 2026-12-12). A lint line
    stays apart when the basic line passes options (` -- `) or excludes (`-X`) one of its specs."""
    out = list(named)
    apart: List[str] = []
    for line in lines:
        at = basic_line_for(line, out)
        if at is None:
            apart.append(line)
        else:
            out[at] = joined(out[at], line)
    return apart + out


def basic_line_for(line: str, named: Sequence[str]) -> Optional[int]:
    """Where in `named` the lint line `line` joins (`joins`), None when it stays apart."""
    lint = TEST_ONLY.match(line)
    if lint is None:
        return None
    return next((i for i, basic in enumerate(named) if joins(lint.group(1), lint.group(2).split(), basic)), None)


def joined(basic: str, line: str) -> str:
    """`basic` (`<module>/testOnly <includes> -<excludes>`) running the lint line's specs its includes do not select too."""
    module, args = basic.split("/", 1)[0], basic.split(" ", 1)[1].split()
    includes = [a for a in args if not a.startswith("-")]
    added = [s for s in line.split(" ", 1)[1].split() if not any(fnmatchcase(s, p) for p in includes)]
    return f"{module}/testOnly " + " ".join(includes + added + [a for a in args if a.startswith("-")])


def joins(module: str, specs: Sequence[str], basic: str) -> bool:
    """Whether `basic` is `module`'s plain testOnly line (no options) that excludes none of `specs`."""
    line = TEST_ONLY.match(basic)
    if line is None or line.group(1) != module or " -- " in basic or "/Test/" in basic:
        return False
    excluded = [a[1:] for a in line.group(2).split() if a.startswith("-")]
    return not any(fnmatchcase(s, p) for s in specs for p in excluded)


def verify_units(c: Check, lints: List[str]) -> List[str]:
    """THE COMBINED TREE'S UNIT TESTS, NARROWED TO WHAT THE CHANGE REACHES (TEST-IMPACT SELECTION, as the identity
    area's): through the kept server only; a cold `sbt -batch` check, or no answer, runs every touched module's unit
    tests. The selection adds, in ANY module, the tests a test-side reader of a changed file reaches, and leaves out
    the lint specs this run already runs. No selection naming the change's readers (ALL, cold, no answer): every
    module's source-walking lints join."""
    plan = nonempty(selection(c, "--unit-plan", c.changed()))
    c.repo.files.replace_text(c.tmp("unit.universe"), selection(c, "--unit-universe", []))
    c.repo.files.replace_text(c.tmp("unit.lints"), "".join(line + "\n" for line in lints) or "\n")
    widen = bool(plan)
    if plan and c.text("sbt_client") == "1":
        narrowed = narrowed_units(c, plan)
        if narrowed is not None:
            plan, widen = narrowed, bool(impact_all(c, "unit"))
    if widen:
        joined = nonempty(selection(c, "--source-lints", plan, ["\n".join(lints)]))
        c.say.log(f"verify: no selection names the change's readers -- every module's source lints join "
                  f"({len(joined)} sbt line(s))", to_err=True)
        plan += joined
    return nonempty(selection(c, "--without-unfetched-gitops", plan))


def narrowed_units(c: Check, plan: List[str]) -> Optional[List[str]]:
    """The unit plan narrowed to the classes the combined change reaches (said); None when there is no selection."""
    answered, why = test_impact(c, "unit")
    c.repo.files.replace_text(c.tmp("unit.select.log"), "".join(line + "\n" for line in why))
    code, out = c.repo.output(["python3", "scripts/ci/identity_impact.py", "plan", "--impact", c.tmp("unit.impact"),
                               "--reads", c.tmp("unit.universe"), "--except", c.tmp("unit.lints")],
                              "".join(line + "\n" for line in plan)) if answered else (1, "")
    if code != 0:
        c.say.warn(f"verify: no test-impact selection ({last_line(c, c.tmp('unit.select.log'))}) -- every touched "
                   "module's unit tests")
        return None
    every = impact_all(c, "unit")
    c.say.log(f"verify: the unit tests the combined change reaches: {len(nonempty(out))} sbt line(s)"
              f"{', every one:' + every[3:] if every else ''}", to_err=True)
    return nonempty(out)


def skipped(c: Check, check: str) -> bool:
    return check in c.repo.env.get("PREPUSH_SKIP", "").split()


def ratchet_rows(c: Check, check: str, paths_mode: str, kind: str, path: str) -> bool:
    """Whether the push's paths select a ratchet's report (`paths_mode`) and the tree has it (`test <kind> <path>`);
    SKIPPED said."""
    if not nonempty(selection(c, paths_mode, c.changed())) or not c.holds(kind, path):
        return False
    if skipped(c, check):
        c.say.warn(f"{check} SKIPPED (PREPUSH_SKIP)")
        return False
    return True


def report_lines(c: Check) -> Tuple[List[str], bool, bool]:
    """The coupling and quality reports' sbt commands, and whether each runs (its old rows removed). A push selecting both
    gets ONE command, `measuredRows` (coupling.sbt), which runs the two side by side."""
    coupling = ratchet_rows(c, "coupling", "--coupling-plan", "-f", "coupling.sbt")
    if coupling:
        for name in COUPLING_FILES:
            c.repo.files.remove(c.tmp(name))
    quality = ratchet_rows(c, "quality", "--quality-plan", "-d", "quality")
    if quality:
        for name in ("quality.rows", "effects.tsv", "touches.tsv", "construction.tsv"):
            c.repo.files.remove(c.tmp(name))
    return report_commands(c, coupling, quality), coupling, quality


def report_commands(c: Check, coupling: bool, quality: bool) -> List[str]:
    """The sbt commands of the selected reports: `measuredRows` for both, else the one's own."""
    coupling_paths = [c.tmp(name) for name in ("coupling.rows", "coupling.md", "coupling.edges", "coupling.fanouts", "coupling.collaborators")]
    site_paths = [c.tmp(name) for name in ("effects.tsv", "touches.tsv", "construction.tsv")]
    if coupling and quality:
        return [" ".join(["measuredRows", *site_paths, c.tmp("quality.rows"), *coupling_paths]), LINT_WARNINGS]
    if quality:
        return quality_lines(c, site_paths)
    return [" ".join(["couplingReport", *coupling_paths])] if coupling else []


def quality_lines(c: Check, site_paths: List[str]) -> List[str]:
    """The quality report alone: the compiled modules and the effect sites from the class files first (the mixed rows join the
    sites with each method's complexity, the list rules read the TASTy: coupling.sbt's `qualityRows` alias, its files kept
    here), then the lint compile's warnings (project/LintCompile.scala), which the Scala warnings gate judges; from a CLEAN
    lint compile (its own classes only, ~23 s for every module): an incremental one records a source recompiled in two Zinc
    cycles with each warning twice (2026-12-25: WorkerWiring's one `throw` exported as 2), so its count would hang on history"""
    return [f"qualityTastyInputs; effectSites {' '.join(site_paths)}",
            f"quality/runMain ratchets.quality.QualityReport --root {c.repo.cwd} --rows {c.tmp('quality.rows')} "
            f"--tasty-inputs target/quality/tasty-inputs.tsv --effects {site_paths[0]} "
            f"--touches {site_paths[1]} --construction {site_paths[2]} "
            f"--collaborators test/resources/coupling-collaborators.tsv",
            LINT_WARNINGS]


def sbt_lines(c: Check) -> Tuple[List[str], List[str]]:
    """The one sbt run's compiles, and its lint specs, basic (or fast) set and --verify-only's unit tests."""
    compiles = selection(c, "--compile-plan", c.changed()).split()
    lints = nonempty(selection(c, "--lint-plan", c.changed()))
    named = [line for line in local_test_lines(c, "fast" if c.text("fast_only") else "basic", "sbt") if line]
    tests = folded(lint_lines(lints), nonempty(selection(c, "--without-unfetched-gitops", named)))
    return compiles, tests + (verify_units(c, lints) if c.text("verify_only") else [])


COMPILE_FAILED = re.compile(r"Compilation failed|compileIncremental")


# A kept server keeps every `set` typed into it until a `session clear`: the check measures the committed build, never a
# session's (2026-12-26: a hand-typed `set ThisBuild / coverageEnabled := true` left in a worktree's server compiled
# scoverage's probes into every production class, and the mixed and clock-reads ratchets refused methods no change touched)
SESSION_CLEAR = "session clear"


def sbt_run(root: str, kept_server: bool, lines: Sequence[str]) -> List[str]:
    """The one run's command: through scripts/sbt-warm, its session's settings dropped first, when the checkout keeps a
    server (a bare `sbt --client` held no busy lock, so the server's keeper could stop it mid-check, 2026-10-19), else
    `sbt -batch`, which starts with none."""
    if kept_server:
        return [f"{root}/scripts/sbt-warm", "; ".join([SESSION_CLEAR, *lines])]
    return ["sbt", "-batch", "-Dsbt.server.forcestart=false", *lines]


MEASURED_TICKET = {"KINOWO_GOV_CORES": "6", "KINOWO_GOV_MEM_GB": "12"}  # two measures at once: 6 cores, two -Xmx6000M heaps


def sbt_ticket(lines: Sequence[str]) -> Dict[str, str]:
    """What the run's governor ticket is charged: `measuredRows` runs the quality and the coupling measures side by side
    (quality's fork holds up to 6 GB, 2026-12-30: each measure alone fit the default ticket), the rest the default."""
    return dict(MEASURED_TICKET) if any(line.startswith("measuredRows ") for line in lines) else {}


def ran_sbt(c: Check, lines: List[str]) -> bool:
    """The one run (sbt_run); its summary when it failed."""
    run = sbt_run(c.text("root"), c.text("sbt_client") == "1", lines)
    if c.logged(run, c.tmp("sbt.log"), sbt_ticket(lines)) == 0:
        return True
    summary(c, c.tmp("sbt.log"))
    return False


def compile_failed(c: Check) -> bool:
    return bool(COMPILE_FAILED.search(c.repo.files.read_text_or(c.tmp("sbt.log"), "")))


def ratchet(c: Check, what: str, rows: str, argv: List[str]) -> bool:
    """A ratchet over the rows sbt wrote (said when it wrote none), its lines on stderr."""
    if not c.need("sbt", "python3", PYTHON_FIX):
        return False
    if not c.repo.files.read_text_or(rows, ""):
        c.say.warn(f"{what} wrote no rows (full log: {c.tmp('sbt.log')})")
        return False
    return c.run([*argv, *c.range_args()], out=STDERR) == 0


def coupling_ratchet(c: Check) -> bool:
    """The coupling ratchet and the exemption table (the one exception model: its rows' dates and whys, a row added or
    loosened under its trailer) both run and both say; the table needs no rows."""
    return worst([0 if ratchet(c, "coupling: sbt couplingReport", c.tmp("coupling.rows"), [
        "python3", "scripts/ci/coupling_ratchet.py", "check", "--current", c.tmp("coupling.rows"), "--edges",
        c.tmp("coupling.edges"), "--fanouts", c.tmp("coupling.fanouts"), "--collaborators",
        c.tmp("coupling.collaborators")]) else 1,
        c.run(["python3", "scripts/design-rules/coupling_exemptions.py", "check", *c.range_args()], out=STDERR)]) == 0


LINT_WARNINGS = "Lint/ratchetsWarnings"  # the lint compile's warnings, deduplicated by the library (report_lines)
WARNINGS_GATE = ["python3", "-B", "-m", "ratchets.scala_warnings", "check"]  # the library's Scala warnings gate (ratchets.tsv's scala-warnings-*)


def quality_ratchet(c: Check) -> bool:
    """The quality ratchet, the data tables, the mixed exceptions, the Scala warnings gate and the Scala naming and design
    rules, every one run and said."""
    rows = c.tmp("quality.rows")
    has_rows = bool(c.repo.files.read_text_or(rows, ""))
    return worst([0 if ratchet(c, "quality: quality/runMain ratchets.quality.QualityReport", rows,
                               ["python3", "scripts/ci/quality_ratchet.py", "check", "--current", rows]) else 1,
                  c.run([*WARNINGS_GATE, *c.range_args()], out=STDERR, env={"PYTHONPATH": "vendor/ratchets/python"}),
                  *(c.run(["python3", f"scripts/design-rules/{table}", "check", "--current", rows, *c.range_args()],
                          out=STDERR) if has_rows else 0 for table in ("data_tables.py", "mixed_exceptions.py")),
                  *(c.run(["python3", f"scripts/design-rules/{tool}", "check", "--languages", "scala", *c.range_args()],
                          out=STDERR) for tool in ("naming_lint.py", "design_check.py", "quality_exception_rows.py"))]) == 0


def ratchets_only(c: Check) -> int:
    """PREPUSH_RATCHETS_ONLY (the fast precheck, scripts/land_precheck.py): the coupling and quality reports and their
    ratchets alone -- no test compiles, lint specs or basic set -- over the classes the kept server has; nothing
    selected (no production Scala changed), nothing run."""
    reports, coupling, quality = report_lines(c)
    if not reports:
        return 0
    if not need_jvm(c, "sbt") or not ran_sbt(c, reports):
        return 1
    return 0 if (not coupling or coupling_ratchet(c)) and (not quality or quality_ratchet(c)) else 1


def sbt(c: Check) -> int:
    return ratchets_only(c) if c.text("PREPUSH_RATCHETS_ONLY") else whole_sbt(c)


def judged(c: Check, coupling: bool, quality: bool) -> int:
    """Every selected ratchet judges its rows, each one said: 0 when all are clear."""
    return worst([int(coupling and not coupling_ratchet(c)), int(quality and not quality_ratchet(c))])


def whole_sbt(c: Check) -> int:
    if unregistered(c) or unselected_reads(c) or not need_jvm(c, "sbt"):
        return 1
    fresh = fetch_gitops(c)
    compiles, tests = sbt_lines(c)
    reports, coupling, quality = report_lines(c)
    # the compiles, then the reports, then the tests: sbt stops at its first failing command, so a failing test no
    # longer keeps the ratchets' rows from being written, and every ratchet judges them
    ran = ran_sbt(c, compiles + reports + tests)
    if not ran and compile_failed(c):
        c.say.warn("sbt: the compile failed, so the coupling and quality reports and the tests did not run; fix the "
                   "compile first (no ratchet could judge anything)")
        return 1
    return worst([int(not ran), int(not fresh), judged(c, coupling, quality), int(ran and traced_reads(c))])
