"""WHICH PASS STORE A RUN READS (script_tests_passed.py's rules, wired for scripts/run-script-tests): none for a run
that is not --changed, under --stress, on CI (GITHUB_ACTIONS: CI is the safety net, its runners' homes outlive a job) or
with RUN_SCRIPT_TESTS_PASS_CACHE=0; else the store under
$RUN_SCRIPT_TESTS_PASSED_DIR (~/.cache/movies/script-tests-passed) and what each test runs under -- this machine's
tools, the floor bash for a floor test, or the Linux image for --linux."""
from __future__ import annotations

import hashlib
import os
from typing import Mapping, Sequence

from processes import machine
from script_tests.script_tests_passed import Capture, Inputs, Keys, Ledger, Memory, Passed, Unremembered, repo_paths, skipped_line, toolchain
from script_tests.select.script_tests_select import Options, Selection, derived_reads, git_in


def wanted(o: Options, env: Mapping[str, str]) -> bool:
    if not o.changed or int(o.stress) or env.get("GITHUB_ACTIONS"):
        return False
    return env.get("RUN_SCRIPT_TESTS_PASS_CACHE") != "0"


def captured_by(env: Mapping[str, str]) -> Capture:
    return lambda argv: machine.output(list(argv), env=dict(env))


def linux_stamps(tag: str, image_recipe: str) -> "tuple[str, str]":
    linux = f"linux {tag}\n" + hashlib.sha256(image_recipe.encode()).hexdigest()
    return linux, linux


def floor_line(capture: Capture, floor_bin: str) -> str:
    """The floor bash's version for a floor test's stamp; nothing when there is no floor."""
    return "\nfloor: " + capture([os.path.join(floor_bin, "bash"), "--version"])[1] if floor_bin else ""


def native_stamps(capture: Capture, floor_bin: str) -> "tuple[str, str]":
    native = toolchain(capture)
    return native, native + floor_line(capture, floor_bin)


def stamps(o: Options, env: Mapping[str, str], floor_bin: str, image_recipe: str) -> "tuple[str, str]":
    """(what a test runs under, what a floor test runs under)."""
    return linux_stamps(o.tag, image_recipe) if o.linux else native_stamps(captured_by(env), floor_bin)


def ledger_for(o: Options, env: Mapping[str, str], chosen: Selection, floor_tests: Sequence[str], floor_bin: str,
               image_recipe: str) -> Memory:
    if not wanted(o, env) or not chosen.tests:
        return Unremembered()
    directory = env.get("RUN_SCRIPT_TESTS_PASSED_DIR") or os.path.expanduser("~/.cache/movies/script-tests-passed")
    native, floored = stamps(o, env, floor_bin, image_recipe)
    derived = chosen.derived or derived_reads(o, chosen.every)
    inputs = Inputs(o.files, o.root, repo_paths(git_in(o.root)), derived, chosen.every)
    return Ledger(Passed(o.files, directory), lambda: Keys(o.files, o.root, inputs),
                  lambda test: floored if test in floor_tests else native,
                  machine.wall, {})


def unpassed(ledger: Memory, chosen: Selection) -> None:
    """`chosen` cut to the tests with no recorded pass, the skip said and counted."""
    selected = len(chosen.tests)
    left = set(ledger.unpassed([t.path for t in chosen.tests]))
    chosen.tests = [t for t in chosen.tests if t.path in left]
    chosen.skipped = selected - len(left)
    if chosen.skipped:
        print(skipped_line(chosen.skipped, selected), flush=True)


def remember(o: Options, env: Mapping[str, str], chosen: Selection, floor_tests: Sequence[str], floor_bin: str,
             image_recipe: str) -> Memory:
    """The run's record, `chosen` already cut to what has no pass in it."""
    ledger = ledger_for(o, env, chosen, floor_tests, floor_bin, image_recipe)
    unpassed(ledger, chosen)
    return ledger
