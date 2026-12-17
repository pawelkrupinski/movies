"""STRICT PYRIGHT, PINNED (scripts/py-quality/report.py's `pyright` and `pyright-other` rows): the type checker of scripts/py-quality's
package.json and its lock, installed by `npm ci` OUTSIDE the checkout -- ~/.cache/kinowo/py-quality/<lock hash>
($KINOWO_TOOL_CACHE for ~/.cache/kinowo), shared by every worktree, as js-quality-report installs its tools (a
node_modules in the tree is read by the next self-test's `grep -r`, Order independence #99) -- and run over the files
asked with the checkout's pyrightconfig.json (strict, Python 3.9). A file's rows are its counts of errors, per kind."""
from __future__ import annotations

import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from typing import Any, Callable, Dict, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from code_tools import pinned_npm_tools  # noqa: E402
import tool_process  # noqa: E402

MANIFESTS = ("package.json", "package-lock.json")


class ToolMissing(Exception):
    """What the machine lacks to run the measure (node, npm), and how to get it: a missing tool blocks the push."""


def tools_dir(env: Mapping[str, str]) -> str:
    """Where the pinned tools live, keyed by the manifest and its lock: a bump installs beside the old set."""
    digest = hashlib.sha256()
    for name in MANIFESTS:
        with open(os.path.join(HERE, name), "rb") as f:
            digest.update(f.read())
    return os.path.join(pinned_npm_tools.cache_root(env), "py-quality", digest.hexdigest()[:16])


def entry(installed: str) -> str:
    return os.path.join(installed, "node_modules", "pyright", "index.js")


def install(installed: str, env: Mapping[str, str]) -> None:
    """`npm ci` into a directory beside `installed`, renamed into place: two installs at once each finish, one wins."""
    if shutil.which("npm") is None:
        raise ToolMissing("npm is not installed (needed once, to install pyright): brew install node")
    try:
        pinned_npm_tools.npm_ci(HERE, MANIFESTS, installed, capture=True, runner=tool_process.SubprocessRunner(), env=env)
    except pinned_npm_tools.NpmFailed as e:
        raise ToolMissing(f"npm ci of pyright failed in {e.build}: {e.said}") from None
    if not os.path.isfile(entry(installed)):
        raise ToolMissing(f"pyright did not install in {installed}")


def ensure(env: Mapping[str, str]) -> str:
    if shutil.which("node") is None:
        raise ToolMissing("node is not installed (pyright runs on it): brew install node")
    installed = tools_dir(env)
    if not os.path.isfile(entry(installed)):
        install(installed, env)
    return entry(installed)


STAGED = ".extensionless.py"  # pyright reads only .py: an extension-less tool is checked as a copy of this name, in a scratch directory


def errors(root: str, files: Sequence[str], env: Mapping[str, str], kinds: Sequence[str],
           kind_of: Callable[[Optional[str]], str]) -> Dict[str, Dict[str, int]]:
    """kind (each of `kinds`, as `kind_of` names the kind of an error's rule) -> file (relative to `root`) -> its strict pyright errors of that kind, for each of `files` (none
    asked: none run). A file with no .py extension is copied as `<file>.extensionless.py` into a temporary directory
    for the run -- never into the checkout, which a parallel self-test may be listing -- with its own directory on the
    extra paths, so its imports resolve as the tool's do; its errors count under its own name."""
    if not files:
        return error_counts({}, root, files, kinds, {}, kind_of)
    pyright = ensure(env)
    with tempfile.TemporaryDirectory(prefix="pyright-staged-") as scratch:
        scratch = os.path.realpath(scratch)
        staged = staged_copies(scratch, files)
        report = run_staged(root, pyright, scratch, files, staged, env)
    return error_counts(report, root, files, kinds, staged, kind_of)


def staged_copies(scratch: str, files: Sequence[str]) -> Dict[str, str]:
    """copy (a path in `scratch`) -> original (relative to the root) for each of `files` with no .py extension."""
    return {os.path.join(scratch, f.replace(os.sep, "__") + STAGED): f for f in files if not f.endswith(".py")}


def staged_config(root: str, config: Mapping[str, Any], staged: Mapping[str, str]) -> Dict[str, Any]:
    """The checkout's pyright config as one placed in the scratch directory: its extra paths made absolute, with each
    staged original's directory and the checkout added, where the tool's own imports resolve."""
    originals = sorted({os.path.dirname(os.path.join(root, original)) for original in staged.values()})
    paths = [os.path.join(root, p) for p in config.get("extraPaths", [])]
    return {**config, "extraPaths": paths + originals + [root]}


def error_counts(report: Mapping[str, Any], root: str, files: Sequence[str], kinds: Sequence[str],
                 staged: Mapping[str, str], kind_of: Callable[[Optional[str]], str]) -> Dict[str, Dict[str, int]]:
    """`errors`' kind -> file -> count from pyright's report: each of `files` at 0 under every kind, each error of severity
    "error" under its rule's kind and its file (a staged copy's under its original's name)."""
    counts: Dict[str, Dict[str, int]] = {kind: {f: 0 for f in files} for kind in kinds}
    for diagnostic in report.get("generalDiagnostics", []):
        if diagnostic.get("severity") == "error":
            path = staged.get(diagnostic["file"]) or os.path.relpath(diagnostic["file"], root)
            of_kind = counts[kind_of(diagnostic.get("rule"))]
            of_kind[path] = of_kind.get(path, 0) + 1
    return counts


def run_staged(root: str, pyright: str, scratch: str, files: Sequence[str], staged: Mapping[str, str],
               env: Mapping[str, str]) -> Dict[str, Any]:
    """pyright's report over `files`: the files with a .py extension under the checkout's own config, as ever, and the
    `staged` ones (copy -> original) as copies written into `scratch` beside a config of their run (a config placed
    elsewhere reads the checkout's files otherwise, so the two runs stay apart)."""
    plain = [f for f in files if f.endswith(".py")]
    reports = [run(root, pyright, plain, env, os.path.join(root, "pyrightconfig.json"))] if plain else []
    if staged:
        for copy, original in staged.items():
            shutil.copyfile(os.path.join(root, original), copy)
        with open(os.path.join(root, "pyrightconfig.json")) as f:
            config = staged_config(root, json.load(f), staged)
        project = os.path.join(scratch, "pyrightconfig.json")
        with open(project, "w") as f:
            json.dump(config, f)
        reports.append(run(root, pyright, sorted(staged), env, project))
    return {"generalDiagnostics": [d for report in reports for d in report.get("generalDiagnostics", [])]}


NUMPY_REQUIREMENTS = "scripts/numpy-requirements.txt"


def python_directory(root: str, env: Mapping[str, str]) -> Optional[str]:
    """The directory whose python3 imports numpy (the pinned tools venv, scripts/python-venv), which pyright resolves
    `import numpy` in scripts/poster_hash.py through; None when the checkout has no such tool or the venv cannot be had
    (the import then reads as a missing-import warning, which the ratchet does not count)."""
    tool = os.path.join(root, "scripts", "python-venv")
    if not os.path.isfile(tool):
        return None
    done = subprocess.run([tool, os.path.join(root, NUMPY_REQUIREMENTS), "numpy"], cwd=root, env=dict(env),
                          capture_output=True, text=True)
    lines = done.stdout.strip().splitlines()
    return lines[-1] if done.returncode == 0 and lines else None


def run(root: str, pyright: str, files: Sequence[str], env: Mapping[str, str], project: str) -> Dict[str, Any]:
    """pyright's --outputjson report over `files`, run under a python3 that has numpy."""
    environment = dict(env)
    directory = python_directory(root, environment)
    if directory:
        environment["PATH"] = directory + os.pathsep + environment.get("PATH", "")
    done = subprocess.run(["node", pyright, "--outputjson", "--project", project,
                           *files], cwd=root, capture_output=True, text=True, env=environment)
    if done.returncode not in (0, 1):
        raise RuntimeError(f"pyright exited {done.returncode}: {done.stderr.strip()[-400:] or done.stdout[-400:]}")
    return json.loads(done.stdout)
