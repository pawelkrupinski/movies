#!/usr/bin/env python3
"""THE CONSUMER CONTRACT of the shared library's parity harness (vendor/ratchets/bin/parity; scripts/library-parity is its entry
point, .github/workflows/library-parity.yml runs it on every library tag): what movies hands the harness to compare two releases of
the library over movies' own tree.

    scripts/library-parity baselines                       the baseline files `--update` writes, one path per line
    scripts/library-parity rows before|after DIR           write every measured TSV into DIR
    scripts/library-parity verdict before|after RANGE      the judges over RANGE (A..B): their exit code and lines
    scripts/library-parity update before|after             rewrite the baselines in place

`after` is the library in vendor/ratchets as checked out (the candidate the workflow swapped in with scripts/ratchets-library sync);
`before` is the release this checkout PINS: the vendor/ratchets of HEAD, exported by `git archive` into target/library-parity/.
The judges and the measures are movies' own scripts, run with $RATCHETS_LIBRARY_PYTHON pointing at the side's `python/`:
the shell gate (scripts/design-rules/shell_gate.py) and the no-synchronized ratchet (scripts/nosync-report), over the shell
measure, the workflow run-block measure and the monitor-use measure the library holds. A measure that moves onto the library
joins `ROWS` and `JUDGES` here in the commit that moves it. Spec: scripts/library_parity_test.py."""
from __future__ import annotations

import os
import sys
import tarfile
import io
from typing import Dict, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib"), os.path.join(HERE, "ci"), os.path.join(HERE, "design-rules")]
import ratchets_path  # noqa: E402
import tool_process  # noqa: E402
from seams import tool_files  # noqa: E402

ROOT = ratchets_path.ROOT
BASELINES = ("test/resources/shell-baseline.tsv", "test/resources/synchronized-baseline.tsv")
SIDES = ("before", "after")
VERBS = {"rows": 1, "verdict": 1, "update": 0}  # each verb and the arguments it takes after the side
EXPORTS = os.path.join("target", "library-parity")
JUDGES: Tuple[Tuple[str, ...], ...] = ((sys.executable, "-B", "scripts/design-rules/shell_gate.py", "check"), ("scripts/nosync-report", "--check"))
UPDATES: Tuple[Tuple[str, ...], ...] = ((sys.executable, "-B", "scripts/design-rules/shell_gate.py", "update"), ("scripts/nosync-report", "--update"))


class CouldNotMeasure(Exception):
    """Exit 2: no comparison could be made (never an empty one that passes)."""


def pinned_python(runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> str:
    """The `python/` of the vendor/ratchets HEAD records (the pinned release), exported once per commit; its directory."""
    head = runner.capture(tool_process.Command(["git", "rev-parse", "HEAD"], env, cwd=ROOT))
    if head.code != 0:
        raise CouldNotMeasure(f"git rev-parse HEAD: {head.stderr.strip()}")
    target = os.path.join(ROOT, EXPORTS, head.stdout.strip())
    if files.is_dir(os.path.join(target, "ratchets")):
        return target
    archive = runner.capture(tool_process.Command(["git", "archive", "--format=tar", "HEAD", "vendor/ratchets/python"], env, cwd=ROOT))
    if archive.code != 0:
        raise CouldNotMeasure(f"HEAD holds no vendor/ratchets/python: {archive.stderr.strip()}")
    with tarfile.open(fileobj=io.BytesIO(archive.stdout_bytes)) as tar:
        for member in tar.getmembers():
            if member.isfile() and "__pycache__" not in member.name:
                inner = member.name.split("python/", 1)[1]
                files.make_directories(os.path.dirname(os.path.join(target, inner)))
                files.write_bytes(os.path.join(target, inner), (tar.extractfile(member) or io.BytesIO()).read())
    return target


def environment(side: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> Dict[str, str]:
    """The environment `side` runs under: `before` the pinned release, `after` the vendored tree as checked out."""
    out = {name: value for name, value in env.items() if name != ratchets_path.OVERRIDE}
    if side == "before":
        out[ratchets_path.OVERRIDE] = pinned_python(runner, env, files)
    return out


def judge(words: Sequence[str], env: Mapping[str, str], extra: Sequence[str]) -> tool_process.Command:
    return tool_process.Command([*words, *extra], env, cwd=ROOT)


def verdict(side: str, rng: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> int:
    """Every judge over the range, the lines they say and the worst exit code (2 over 1 over 0)."""
    side_env = environment(side, runner, env, files)
    worst = 0
    for words in JUDGES:
        done = runner.capture(judge(words, side_env, ("--range", rng)))
        sys.stdout.write(done.stdout)
        sys.stderr.write(done.stderr)
        worst = max(worst, done.code)
    return worst


def update(side: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> int:
    side_env = environment(side, runner, env, files)
    return max(runner.capture(judge(words, side_env, ())).code for words in UPDATES)


def measure_rows(directory: str) -> int:
    """EVERY row each library measure reads off every tracked file, past a limit or not, into `directory` (the gates' own rows hold only
    the ones past a limit, which is little to compare); run under a side's environment by `rows`."""
    ratchets_path.enable()
    import shell_gate  # noqa: PLC0415 - after enable(): shell_gate imports the library
    import nosync_report  # noqa: PLC0415
    from ratchets import nosync_measure  # noqa: PLC0415
    import ratchet_report_cli  # noqa: PLC0415
    import tool_git  # noqa: PLC0415
    files, git = tool_files.Files(tool_files.LocalDisk(), ROOT), tool_git.Git.here(ROOT)
    shell = [f"{kind}\t{key}\t{value}" for path, text in sorted(shell_gate.shell_files(git, files).items())
             for kind, key, value in shell_gate.shell_measure.rows(path, text)]
    runs = [f"{kind}\t{key}\t{value}" for path, text in sorted(shell_gate.run_blocks(git, files).items())
            for kind, key, value in shell_gate.run_rows(path, text)]
    monitors = [f"{kind}\t{key}\t{value}" for kind, key, value in nosync_measure.rows(ratchet_report_cli.sources(git, files, nosync_measure.holds))]
    for name, rows in (("shell-rows.tsv", shell), ("workflow-run-rows.tsv", runs), ("nosync-rows.tsv", monitors)):
        if not rows:
            raise CouldNotMeasure(f"{name}: no row measured, nothing to compare")
        files.make_directories(directory)
        files.write_text(os.path.join(directory, name), "\n".join(rows) + "\n")
    return 0


def contract(argv: Sequence[str], runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> int:
    """One contract call: `baselines`, the private `measure-rows DIR`, or `<verb> <side> [<argument>]`."""
    if list(argv) == ["baselines"]:
        print("\n".join(BASELINES))
        return 0
    if len(argv) == 2 and argv[0] == "measure-rows":
        return measure_rows(argv[1])
    if len(argv) < 2 or argv[0] not in VERBS or argv[1] not in SIDES or len(argv) - 2 != VERBS[argv[0]]:
        print(__doc__, file=sys.stderr)
        return 2
    verb, side, *rest = argv
    if verb == "verdict":
        return verdict(side, rest[0], runner, env, files)
    if verb == "update":
        return update(side, runner, env, files)
    side_env = environment(side, runner, env, files)
    return runner.run(tool_process.Command([sys.executable, "-B", os.path.abspath(__file__), "measure-rows", rest[0]], side_env, cwd=ROOT))


def main(argv: Sequence[str]) -> int:
    """The composition root: this checkout's files, the real runner, this process's environment."""
    try:
        return contract(argv, tool_process.SubprocessRunner(), dict(os.environ), tool_files.Files(tool_files.LocalDisk(), ROOT))
    except CouldNotMeasure as error:
        print(f"library-parity: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
