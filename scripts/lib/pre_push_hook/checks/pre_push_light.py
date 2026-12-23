"""THE LIGHT CHECKS (scripts/hooks/pre-push's header says what each guards): the checks that run a lint, a generator's
drift check or a commit rule over what the push changed, each in seconds -- eslint, jsquality, pyquality, drift,
snapshot, dashboards, metricalerts, actionlint, shellcheck, newchecks, schedules, docrefs, allowlists, driftguards, puremove,
stampcarry, judgements, ios, configquality, nosync, estimates, concepts. What every check runs over is pre_push_check's; the
names that start them are pre_push_registry's."""
from __future__ import annotations

import re
from typing import Callable, List, Optional

from processes import machine
from pre_push_hook.checks.pre_push_check import (Check, NODE_FIX, PYTHON_FIX, STDERR, from_to_end, tail, with_following,
                                                  worst)

GH_SECONDS = "15"
JUDGEMENTS = "test/resources/fixtures/identity-judgements.tsv"
SERVED_JQ = '[.[] | select(.conclusion == "success" or .conclusion == "failure")][0:3][].databaseId'
FAILURES = re.compile(r"^FAIL|^ERROR|AssertionError")


# ── the checks ──
def eslint(c: Check) -> int:
    if not c.need("eslint", "npm", NODE_FIX):
        return 1
    if not c.holds("-x", "node_modules/.bin/eslint"):
        c.say.log("installing ESLint (npm ci, once per worktree)")
        if c.run(["npm", "ci", "--no-audit", "--no-fund", "--silent"], out=machine.QUIET) != 0:
            return 1
    return c.run(["npm", "run", "--silent", "lint"])


def quality_tools(c: Check, check: str, report: str, installed: str) -> bool:
    """node and python3, and npm unless `report --tools-dir` already holds the tools (`installed` under it)."""
    if not (c.need(check, "node", NODE_FIX) and c.need(check, "python3", PYTHON_FIX)):
        return False
    tools = c.answer([report, "--tools-dir"])[1].rstrip("\n")
    return (c.holds("-x" if installed.endswith("eslint") else "-f", f"{tools}/{installed}")
            or c.need(check, "npm", "install Node.js with npm (brew install node)"))


def design_rules(c: Check, language: str) -> int:
    """The general design rules over a language (scripts/design-rules: names, fan-out, distance, layers, the lint), and the rows of
    its families kept on purpose (family_exceptions.py)."""
    return worst(c.run(["python3", f"scripts/design-rules/{tool}", "check", "--languages", language, *c.range_args()],
                       out=STDERR) for tool in ("naming_lint.py", "design_check.py", "family_exceptions.py", "quality_exception_rows.py"))




def jsquality(c: Check) -> int:
    # the tools are js-quality-report's to install, once per lock and OUTSIDE the checkout (--tools-dir): an `npm ci` in
    # scripts/js-quality here left node_modules in every check's tree, for a self-test's `grep -r` to read (#99)
    if not quality_tools(c, "jsquality", "scripts/js-quality-report", "node_modules/.bin/eslint"):
        return 1
    return worst([c.run(["scripts/js-quality-report", "--check", *c.range_args()], out=STDERR),
                  design_rules(c, "js")])


SHARED_LIBRARY = ("vendor/ratchets/", "scripts/ratchets_lib/")  # what every ratchet tool gets its types from


def pyquality(c: Check) -> int:
    # pyright is py-quality-report's to install, once per lock and OUTSIDE the checkout (--tools-dir), as js-quality's
    if not quality_tools(c, "pyquality", "scripts/py-quality-report", "node_modules/pyright/index.js"):
        return 1
    paths = c.tmp("pyquality-paths")  # strict pyright over the push's own files; the rest keep their rows
    c.repo.files.write_text(paths, c.text("changed") + "\n")
    # ...unless the push changes the shared library or its path: every tool passes it types, so a change there reaches files the push
    # does not list (2026-12-20: 15 errors in weekly_exceptions.py after the trailers move, unseen until a later push touched it)
    only_changed = [] if any(p.startswith(SHARED_LIBRARY) for p in c.changed()) else ["--paths", paths]
    return worst([c.run(["scripts/py-quality-report", "--check", *only_changed, *c.range_args()], out=STDERR),
                  design_rules(c, "py")])


def drift(c: Check) -> int:
    if not c.need("drift", "python3", PYTHON_FIX):
        return 1
    # data/us/scripts/generate_roster.py needs timezonefinder: the PATH's python3 when it has it, else the pinned venv
    # scripts/timezonefinder-python builds once (2026-11-17: Homebrew's python refuses a pip install, PEP 668)
    code, out, err = c.both([f"{c.scripts()}/timezonefinder-python"])
    if code != 0:
        c.say.raw(err)
        return c.missing("drift", "python3's timezonefinder",
                         "scripts/timezonefinder-python (it builds the pinned venv; its error is above)")
    log = c.tmp("drift.log")
    # GeoNames' Polish gazetteer, kept in the shared git dir so every worktree downloads it once.
    env = {"PATH": f"{out.rstrip(chr(10))}:{c.repo.env.get('PATH', '')}",
           "GEONAMES_CACHE": f"{c.common_dir()}/kinowo-cache/geonames"}
    if c.logged(["scripts/ci/generated-artefacts-drift.sh"], log, env) == 0:
        return 0
    lines = c.log_text(log)
    c.shown(from_to_end(lines, re.compile("::error::"))[:80] if any("::error::" in line for line in lines)
            else tail(lines, 30))
    return 1


def snapshot(c: Check) -> int:
    log = c.tmp("snapshot.log")
    if c.logged(["scripts/read-model-snapshot-inputs.sh", "check", c.text("head_sha")], log) == 0:
        return 0
    c.shown(tail(c.log_text(log), 40))
    c.say.warn(f"full log: {log}")
    return 1


def dashboards(c: Check) -> int:
    if not c.need("dashboards", "python3", PYTHON_FIX):
        return 1
    log = c.tmp("dashboards.log")
    if c.logged(["python3", "infra/test/test_dashboards.py"], log) == 0:
        return 0
    c.shown(with_following(c.log_text(log), FAILURES, 3)[:40])
    return 1


def metricalerts(c: Check) -> int:
    if not c.need("metricalerts", "python3", PYTHON_FIX):
        return 1
    tools = c.scripts()
    code, yaml_bin = c.answer([f"{tools}/python-venv", f"{tools}/pyyaml-requirements.txt", "yaml"])
    if code != 0:
        return c.missing("metricalerts", "python3's PyYAML",
                         "scripts/python-venv (it builds the pinned venv; its error is above)")
    log = c.tmp("metricalerts.log")
    path = {"PATH": f"{yaml_bin.rstrip(chr(10))}:{c.repo.env.get('PATH', '')}"}
    for test in ("test_metric_alert_coverage.py", "app_metrics_absent.py"):  # the lint, then the generated alerts current
        if c.logged(["python3", f"infra/test/{test}"], log, path) != 0:
            c.shown(from_to_end(c.log_text(log), FAILURES)[:60])
            return 1
    return 0


def actionlint(c: Check) -> int:
    """actionlint over the changed workflows; a composite action's `run:` blocks, which actionlint does not lint,
    through scripts/ci/shellcheck-action-runs.sh. CI's `Workflow lint` step runs both over the whole tree."""
    workflows = [p for p in c.changed() if re.search(r"^\.github/workflows/.*\.ya?ml$", p)]
    actions = [p for p in c.changed() if re.search(r"^\.github/actions/[^/]*/action\.ya?ml$", p)]
    code = 0
    if workflows:
        if c.found("actionlint"):
            code |= c.run(["actionlint", *workflows], env={"SHELLCHECK_OPTS": "-S warning"}) != 0
        else:
            code |= c.missing("actionlint", "actionlint", "brew install actionlint")
    if actions:
        if c.found("shellcheck"):
            code |= c.run(["scripts/ci/shellcheck-action-runs.sh", *actions]) != 0
        else:
            code |= c.missing("actionlint", "shellcheck", "brew install shellcheck")
    return int(code)


def shellcheck(c: Check) -> int:
    """Fail on a warning the push ADDS: each changed script's warnings counted at the base and at HEAD."""
    if not c.need("shellcheck", "shellcheck", "brew install shellcheck"):
        return 1
    shell = c.shell_paths()
    # local-tests.txt, lint-registry.tsv, pre-push-capabilities: the hook's tables, no shell
    return int(any([added_warnings(c, p) for p in shell if p and not is_table(c, p)]))


def is_table(c: Check, path: str) -> bool:
    """A table beside the hook: a .txt / .tsv, or a file under scripts/hooks/ with no `#!` line (pre-push-capabilities)."""
    return path.endswith((".txt", ".tsv")) or (path.startswith("scripts/hooks/")
                                                 and not c.repo.files.read_text_or(path, "").startswith("#!"))


def added_warnings(c: Check, path: str) -> bool:
    """Whether the push adds shellcheck warnings to `path`, said with them."""
    after, before, base = c.warnings(path, c.repo.cwd), 0, c.text("base_sha")
    if c.repo.git("cat-file", "-e", f"{base}:{path}")[0] == 0:
        copy = c.tmp("base.sh")
        c.repo.files.write_text(copy, c.repo.git_out("show", f"{base}:{path}"))
        before = c.warnings(copy, c.repo.files.path(path.rsplit("/", 1)[0] if "/" in path else "."))
    if after <= before:
        return False
    c.say.warn(f"{path}: shellcheck warnings {before} → {after}")
    c.run(["shellcheck", "-S", "warning", path], out=STDERR)
    return True


def python_tool(check: str, *argv: str) -> Callable[[Check], int]:
    def run(c: Check) -> int:
        return c.run(["python3", *argv]) if c.need(check, "python3", PYTHON_FIX) else 1
    return run


def commit_rules(rules: str) -> Callable[[Check], int]:
    """THE DRIFT GATE'S COMMIT RULES (the header's `allowlists` and `driftguards`): one walker, scripts/ci/commit_rules.py."""
    def run(c: Check) -> int:
        if not c.need(rules, "python3", PYTHON_FIX):
            return 1
        return c.run(["python3", "scripts/ci/commit_rules.py", rules, *c.range_args()])
    return run


def puremove(c: Check) -> int:
    """A PURE MOVE'S CLAIM HOLDS (the header's `puremove`): each commit saying `Pure-Move:` is one, by the check
    identity-what-if runs, over that commit alone."""
    if not c.need("puremove", "python3", PYTHON_FIX):
        return 1
    code = 0
    for r in c.ranges():
        for sha in c.repo.lines("rev-list", "--reverse", r):
            code |= pure_move(c, sha)
    return code


def pure_move(c: Check, sha: str) -> int:
    claim = "\n".join(c.repo.lines("log", "-1", "--format=%(trailers:key=Pure-Move,valueonly,unfold)", sha))
    if not claim:
        return 0
    if claim != "verified":
        c.say.warn(f"puremove: {sha[:9]} says 'Pure-Move: {claim}': the trailer is 'Pure-Move: verified', or none")
        return 1
    log = c.tmp(f"puremove.{sha}")
    if c.logged(["scripts/pure-move-check", f"{sha}^..{sha}"], log) == 0:
        c.say.log(f"puremove: {sha[:9]} is a pure move")
        return 0
    c.say.raw(c.repo.files.read_text_or(log, ""))
    c.say.warn(f"puremove: {sha[:9]} says 'Pure-Move: verified' but scripts/pure-move-check does not find a pure move: "
               "drop the trailer (and run scripts/identity-what-if) or make the commit one")
    return 1


def stampcarry(c: Check) -> int:
    """A CARRIED STAMP IS PROVEN (the header's `stampcarry`): every carry row the push adds or changes, proven again."""
    if not c.need("stampcarry", "python3", PYTHON_FIX):
        return 1
    return int(any([c.run(["scripts/identity-stamp-carry", "verify", r]) != 0 for r in c.ranges()]))


def served_takes(c: Check) -> List[str]:
    """The takes the newest decided Identity model convergence legs served, as `<dir>/<cc>-takes/<cc>.json.gz` under a
    cache kept per run in the shared git dir; none (warned) when gh cannot fetch them in time. A run that reused an
    earlier run's verdict (scripts/ci/convergence_reuse.py) ran no leg and served nothing: the next one back is read,
    up to three."""
    code, out = c.bounded(c.repo.env.get("PREPUSH_GH_SECONDS") or GH_SECONDS,
                        ["gh", "run", "list", "--workflow", "Identity model convergence", "--branch", "main", "--status",
                         "completed", "--limit", "30", "--json", "databaseId,conclusion", "--jq", SERVED_JQ],
                        machine.PIPE)
    runs = out.split() if code == 0 else []
    if not runs:
        c.say.warn("judgements: no Identity model convergence run to read served takes from — served check SKIPPED")
        return []
    for run in runs:
        found = served_of(c, run)
        if found:
            return found
    c.say.warn(f"judgements: could not fetch the served takes of runs {' '.join(runs)} — served check SKIPPED")
    return []


def served_of(c: Check, run: str) -> List[str]:
    files = c.repo.files
    cache = f"{c.common_dir()}/kinowo-cache/served-takes/{run}"
    if not files.is_dir(cache):
        # Agents push at once and share this cache: each downloads into a directory of its own, and only the first to
        # finish renames it into place (rename(2) onto a filled directory fails; `mv` would nest it inside).
        files.make_directories(cache.rsplit("/", 1)[0])
        part = c.temporary_directory(f"{cache}.part.XXXXXX")
        if not part:
            return []
        fetched = c.bounded("120", ["gh", "run", "download", run, "-p", "convergence-diagnostics-*-convergence",
                                     "-D", part], machine.QUIET)[0]
        if fetched != 0 or not files.rename(part, cache):
            c.quietly(["rm", "-rf", part])
            if fetched != 0:
                return []
    return [p for p in files.under(cache) if re.search(r"-takes/[^/]*\.json\.gz$", p)]


def judgements(c: Check) -> int:
    if not c.need("judgements", "python3", PYTHON_FIX):
        return 1
    served: List[str] = []
    before = ""
    # --fast-only (THE COMBINED FILES): the files' own consistency; each member's own check read the served takes.
    if not c.text("fast_only") and JUDGEMENTS in c.changed():
        if not c.need("judgements", "gh", "brew install gh"):
            return 1
        served = served_takes(c)
        code, text = c.repo.git("show", f"{c.text('base_sha')}:{JUDGEMENTS}")
        if code == 0:
            before = c.tmp("judgements-before.tsv")
            c.repo.files.write_text(before, text)
    # --replay-head: the takes the push newly judges wrong judged at the PUSHED code (identity-slice), not the last leg's
    argv = ["python3", "scripts/ci/identity_judgements_lint.py"]
    argv += ["--served", *served] if served else []
    argv += ["--before", before, "--replay-head"] if before else []
    return c.run(argv)


def missing_tool(c: Check, name: str, script: str, nothing: str, test: str = "-f") -> Optional[int]:
    """The status that ends check `name` before it runs `script` -- 1 when python3 is missing (it BLOCKS), 0 with a
    warning when this tree has no `script` (`test` is the `[` flag it must pass) -- or None when the check can run."""
    if not c.need(name, "python3", PYTHON_FIX):
        return 1
    if not c.holds(test, script):
        c.say.warn(f"{name}: this tree has no {script}: {nothing}")
        return 0
    return None


def mobilequality(c: Check) -> int:
    # THE SWIFT AND KOTLIN QUALITY RATCHETS: lizard is scripts/python-venv's to build, once per lock and OUTSIDE the
    # checkout (~/.cache/kinowo-python-venvs); a venv that cannot be built fails the check with its fix (BLOCKS)
    ended = missing_tool(c, "mobilequality", "scripts/mobile-quality-report", "nothing to measure", "-x")
    if ended is not None:
        return ended
    return worst([c.run(["scripts/mobile-quality-report", "--check", *c.range_args()], out=STDERR),
                  design_rules(c, "swift,kotlin")])  # the general design rules over mobile_facts.py's Swift and Kotlin


def python_report(c: Check, name: str, script: str, check: str = "--check") -> int:
    # a pure-python3 ratchet report (`<script> --check`, or its `check` command): a missing python3 BLOCKS
    ended = missing_tool(c, name, script, "nothing to gate")
    if ended is not None:
        return ended
    return int(c.run([script, check, *c.range_args()], out=STDERR) != 0)


def docrefs(c: Check) -> int:
    # the living docs name no missing path (the header's `docrefs`)
    ended = missing_tool(c, "docrefs", "scripts/ci/doc_refs.py", "nothing to check")
    if ended is not None:
        return ended
    return c.run(["python3", "scripts/ci/doc_refs.py"])


def catalogue(c: Check) -> int:
    # docs/tools.md is rendered from every tool, workflow, hook and skill (the header's `catalogue`)
    ended = missing_tool(c, "catalogue", "scripts/tool_catalogue.py", "nothing to check")
    if ended is not None:
        return ended
    return c.run(["python3", "scripts/tool_catalogue.py", "--check"])


def shellgate(c: Check) -> int:
    # THE SHELL MIGRATION GATE: a shell tool past a limit is migrated to Python, never admitted
    ended = missing_tool(c, "shellgate", "scripts/design-rules/shell_gate.py", "nothing to gate")
    if ended is not None:
        return ended
    return int(c.run(["python3", "scripts/design-rules/shell_gate.py", "check", *c.range_args()], out=STDERR) != 0)


def ios(c: Check) -> int:
    return c.run(["scripts/ios-compile-check.sh"])
