#!/usr/bin/env python3
"""THE CONSUMER CONTRACT of the shared library's parity harness (vendor/ratchets/bin/parity; scripts/library-parity is its entry
point, .github/workflows/library-parity.yml runs it on every library tag): what movies hands the harness to compare two releases of
the library over movies' own tree.

    scripts/library-parity baselines                       the baseline files `--update` writes, one path per line
    scripts/library-parity rows before|after DIR           write every measured TSV into DIR
    scripts/library-parity verdict before|after RANGE      the judges over RANGE (A..B): their exit code and lines
    scripts/library-parity update before|after             rewrite the baselines in place
    scripts/library-parity shard-fixtures FILE I/N         FILE's lines whose range is in shard I of N (comments and blanks kept)

A verdict run with $PARITY_SHARD=I/N judges only the ranges of shard I of N and answers the other ranges with an empty exit 0 on
both sides (equal, so no difference); the workflow gives each of N jobs one shard of the fixtures and the newest ranges, so the
shards together judge every range once (a range's shard is the crc32 of its text modulo N).

`after` is the library in vendor/ratchets as checked out (the candidate the workflow swapped in with scripts/ratchets-library sync);
`before` is the release this checkout PINS: the vendor/ratchets of HEAD, exported by `git archive` into target/library-parity/.
The judges and the measures are movies' own scripts, run with $RATCHETS_LIBRARY_PYTHON pointing at the side's `python/`:
the shell gate (shell_gate.py), the no-synchronized ratchet (scripts/nosync-report) and the design gate and naming lint (design_check.py,
naming_lint.py) and the Python quality gate (py_quality_report.py --check-quality; the typing gate's pyright is the library's pinned one, its baseline compared by `update`), over the shell measure, the workflow run-block measure, the monitor-use measure and the design measure the library holds. A measure that moves onto the library joins `JUDGES`, `UPDATES`
and `measure_rows` here in the commit that moves it. Spec: library_parity_test.py."""
from __future__ import annotations

import io
import os
import re
import sys
import tarfile
import zlib
from dataclasses import dataclass
from typing import Callable, Dict, Iterable, List, Mapping, Optional, Sequence, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, *(os.path.join(os.path.dirname(HERE), name) for name in ("lib", "ci", "ratchets_lib"))]
import ratchets_path  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams import tool_files  # noqa: E402

ROOT = ratchets_path.ROOT
BASELINES = ("test/resources/shell-baseline.tsv", "test/resources/synchronized-baseline.tsv", "test/resources/design-baseline.tsv",
             "test/resources/py-quality-baseline.tsv", "test/resources/py-types-baseline.tsv")
SIDES = ("before", "after")
VERBS = {"rows": 1, "verdict": 1, "update": 0}  # each verb and the arguments it takes after the side
EXPORTS = os.path.join("target", "library-parity")
LIBRARY_DIRECTORIES = ("python", "defaults", "node")  # what a gate reads of the pinned release: the package, the shared defaults, js-quality's node package
LIBRARY_PATHS = tuple(f"vendor/ratchets/{directory}" for directory in LIBRARY_DIRECTORIES)
JUDGES: Tuple[Tuple[str, ...], ...] = (
    (sys.executable, "-B", "scripts/design-rules/shell_gate.py", "check"), ("scripts/nosync-report", "--check"),
    (sys.executable, "-B", "scripts/design-rules/design_check.py", "check"), (sys.executable, "-B", "scripts/design-rules/naming_lint.py", "check"),
    (sys.executable, "-B", "scripts/py_quality_report.py", "--check-quality"))
UPDATES: Tuple[Tuple[str, ...], ...] = (
    (sys.executable, "-B", "scripts/design-rules/shell_gate.py", "update"), ("scripts/nosync-report", "--update"),
    (sys.executable, "-B", "scripts/design-rules/design_check.py", "update"), ("scripts/py-quality-report", "--update"))


SHARD_VARIABLE = "PARITY_SHARD"


def parse_shard(text: str) -> Tuple[int, int]:
    """(index, count) of an `I/N` shard spec with 0 <= I < N; CouldNotMeasure otherwise."""
    match = re.fullmatch(r"(\d+)/(\d+)", text)
    if not match or not 0 <= int(match.group(1)) < int(match.group(2)):
        raise CouldNotMeasure(f"{text!r} is no shard: want I/N with 0 <= I < N")
    return int(match.group(1)), int(match.group(2))


def in_shard(rng: str, shard: Tuple[int, int]) -> bool:
    """Whether the range belongs to shard (index, count): each range is in exactly one shard of its count."""
    index, count = shard
    return zlib.crc32(rng.encode()) % count == index


def shard_fixtures(text: str, shard: Tuple[int, int]) -> str:
    """The fixtures file's comment and blank lines and the rows whose range (second column) is in the shard."""
    keep = [line for line in text.splitlines()
            if not line.strip() or line.startswith("#") or in_shard(line.split("\t")[1], shard)]
    return "\n".join(keep) + "\n"


class CouldNotMeasure(Exception):
    """Exit 2: no comparison could be made (never an empty one that passes)."""


@dataclass(frozen=True)
class Call:
    """One contract call: a verb, the side it runs, and its one argument (a directory or a range) when it takes one."""
    verb: str
    side: str
    argument: str


def parse(argv: Sequence[str]) -> Optional[Call]:
    """The call `argv` names, None when it is off the contract's shape."""
    if len(argv) < 2 or argv[0] not in VERBS or argv[1] not in SIDES or len(argv) - 2 != VERBS[argv[0]]:
        return None
    return Call(argv[0], argv[1], argv[2] if len(argv) > 2 else "")


def vendored_tree(archive: bytes, subdirectory: str) -> Dict[str, bytes]:
    """{path below vendor/ratchets/<subdirectory>: bytes} of a `git archive` of it, bytecode caches left out."""
    out: Dict[str, bytes] = {}
    marker = f"vendor/ratchets/{subdirectory}/"
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        for member in tar.getmembers():
            if member.isfile() and member.name.startswith(marker) and "__pycache__" not in member.name:
                out[member.name[len(marker):]] = (tar.extractfile(member) or io.BytesIO()).read()
    return out


def git_or_fail(runner: tool_process.Runner, env: Mapping[str, str], argv: List[str], failure: str) -> tool_process.Captured:
    """`git <argv>` in the checkout, its captured result; CouldNotMeasure `<failure>: <stderr>` when it fails."""
    done = runner.capture(tool_process.Command(["git", *argv], env, cwd=ROOT))
    if done.code != 0:
        raise CouldNotMeasure(f"{failure}: {done.stderr.strip()}")
    return done


def head_commit(runner: tool_process.Runner, env: Mapping[str, str]) -> str:
    return git_or_fail(runner, env, ["rev-parse", "HEAD"], "git rev-parse HEAD").stdout.strip()


def head_library(runner: tool_process.Runner, env: Mapping[str, str]) -> bytes:
    """`git archive` of the LIBRARY_DIRECTORIES of vendor/ratchets that HEAD records (the pinned release)."""
    done = git_or_fail(runner, env, ["archive", "--format=tar", "HEAD", *LIBRARY_PATHS],
                    "HEAD holds no vendor/ratchets python/, defaults/ and node/")
    return done.stdout_bytes


def export_file(files: tool_files.Files, target: str, path: str, data: bytes) -> None:
    """Whole or not at all: the workflow judges ranges concurrently (`parity verdicts --jobs`), and every `before` call exports
    the same pinned release while the others import it."""
    files.replace_bytes(os.path.join(target, path), data)


def pinned_trees(archive: bytes, exports: str, target: str) -> List[Tuple[str, Dict[str, bytes]]]:
    """(directory, tree) for each LIBRARY_DIRECTORIES entry of the archive: `python/` into `target`, the others beside it in `exports`."""
    return [(target if directory == "python" else os.path.join(exports, directory), vendored_tree(archive, directory))
            for directory in LIBRARY_DIRECTORIES]


def pinned_python(runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> str:
    """The `python/` of the pinned release, exported (again) into a directory named by the commit; that directory. Its `defaults/` is
    exported beside the commit's directory, where the library looks for it (python root/../defaults), and so is `node/`
    (python root/../node/js-quality, which js_modules.py reads)."""
    exports = os.path.join(ROOT, EXPORTS)
    target = os.path.join(exports, head_commit(runner, env))
    for destination, tree in pinned_trees(head_library(runner, env), exports, target):
        for path, data in tree.items():
            export_file(files, destination, path, data)
    return target


def without_override(env: Mapping[str, str]) -> Dict[str, str]:
    return {name: value for name, value in env.items() if name != ratchets_path.OVERRIDE}


def environment(side: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> Dict[str, str]:
    """The environment `side` runs under: `before` the pinned release, `after` the vendored tree as checked out."""
    out = without_override(env)
    if side == "before":
        out[ratchets_path.OVERRIDE] = pinned_python(runner, env, files)
    return out


def judge_commands(rng: str, side_env: Mapping[str, str]) -> List[tool_process.Command]:
    return [tool_process.Command([*words, "--range", rng], side_env, cwd=ROOT) for words in JUDGES]


def transcript(done: Sequence[tool_process.Captured]) -> Tuple[str, str]:
    """What the judges said: their standard output and their standard error, each in judge order."""
    return "".join(each.stdout for each in done), "".join(each.stderr for each in done)


def worst_code(done: Sequence[tool_process.Captured]) -> int:
    return max(each.code for each in done)


def say(out: str, err: str) -> None:
    sys.stdout.write(out)
    sys.stderr.write(err)


def verdict(side: str, rng: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> int:
    """Every judge over the range, the lines they say and the worst exit code (2 over 1 over 0)."""
    done = list(map(runner.capture, judge_commands(rng, environment(side, runner, env, files))))
    say(*transcript(done))
    return worst_code(done)


# A gate's refusal, by the shape the library's engine prints it in: a header ending in `:`, then its indented items (`  - <row>`)
# and advice. A line outside such a block (a tool installing or building itself on first use, a progress note) is none of it.
REFUSAL_BLOCK = re.compile(r"^[^ \n][^\n]*:\n(?:  [^\n]*\n)+", re.MULTILINE)


def refusal_blocks(text: str) -> str:
    return "".join(REFUSAL_BLOCK.findall(text if text.endswith("\n") else text + "\n"))


def refused(done: Sequence[tool_process.Captured]) -> Tuple[str, str]:
    """What the refusing updates' gates said, standard output and error, each in update order: their refusal blocks alone."""
    return ("".join(refusal_blocks(each.stdout) for each in done if each.code),
            "".join(refusal_blocks(each.stderr) for each in done if each.code))


def update(side: str, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> int:
    """Every update, what a refusing one refused (`parity updates --expected` reads it; nothing else: an update that wrote
    its baseline and a tool's first-use setup say what one side alone may say) and the worst exit code."""
    side_env = environment(side, runner, env, files)
    done = [runner.capture(tool_process.Command(list(words), side_env, cwd=ROOT)) for words in UPDATES]
    say(*refused(done))
    return worst_code(done)


def _row_lines(texts: Mapping[str, str], rows: Callable[[str, str], Iterable[Tuple[str, str, object]]]) -> List[str]:
    """One `kind<TAB>key<TAB>value` line per measured row of every text, in path order."""
    return [f"{kind}\t{key}\t{value}" for path, text in sorted(texts.items()) for kind, key, value in rows(path, text)]


def shell_lines(git: tool_git.Git, files: tool_files.Files) -> List[str]:
    import shell_gate  # noqa: PLC0415 - after ratchets_path.enable(): shell_gate imports the library
    return _row_lines(shell_gate.shell_files(git, files), shell_gate.shell_measure.rows)


def run_lines(git: tool_git.Git, files: tool_files.Files) -> List[str]:
    import shell_gate  # noqa: PLC0415
    return _row_lines(shell_gate.run_blocks(git, files), shell_gate.run_rows)


def monitor_lines(git: tool_git.Git, files: tool_files.Files) -> List[str]:
    import ratchet_report_cli  # noqa: PLC0415
    from ratchets import nosync_measure  # noqa: PLC0415
    return [f"{kind}\t{key}\t{value}" for kind, key, value in nosync_measure.rows(ratchet_report_cli.sources(git, files, nosync_measure.holds))]


def design_lines(git: tool_git.Git, files: tool_files.Files) -> List[str]:
    """Every design-measure row of every language the registry enables, as the gate reads them (the library's own git and files)."""
    from ratchets import config, design_languages, design_measure, rules_table, tool_git as library_git, tool_process as library_process  # noqa: PLC0415
    from ratchets.seams import tool_files as library_files  # noqa: PLC0415
    reader, library = library_files.Files.here(), library_git.Git.here(ROOT)
    registry = config.load(reader, ROOT, library_process.environment())
    rules = rules_table.load(reader, registry.setting("design-rules"))
    found = design_languages.read(library, reader, registry, set(design_languages.enabled(registry)), [])
    return [f"{kind}\t{key}\t{value}" for kind, key, value in design_measure.rows_of(found, rules)]


def empty_files(named: Mapping[str, Sequence[str]]) -> List[str]:
    """The files that measured no row at all: nothing to compare there (a measure that read the wrong tree)."""
    return sorted(name for name, rows in named.items() if not rows)


def measure_rows(directory: str, git: tool_git.Git, files: tool_files.Files) -> int:
    """EVERY row each library measure reads off every tracked file, past a limit or not, into `directory` (the gates' own rows hold
    only the ones past a limit, which is little to compare); run under a side's environment by `rows`."""
    ratchets_path.enable()
    named = {"shell-rows.tsv": shell_lines(git, files), "workflow-run-rows.tsv": run_lines(git, files),
             "nosync-rows.tsv": monitor_lines(git, files), "design-rows.tsv": design_lines(git, files)}
    if empty_files(named):
        raise CouldNotMeasure(f"{', '.join(empty_files(named))}: no row measured, nothing to compare")
    files.make_directories(directory)
    for name, rows in named.items():
        files.write_text(os.path.join(directory, name), "\n".join(rows) + "\n")
    return 0


def outside_shard(rng: str, env: Mapping[str, str]) -> bool:
    """Whether $PARITY_SHARD names a shard the range is not in."""
    spec = env.get(SHARD_VARIABLE)
    return bool(spec) and not in_shard(rng, parse_shard(spec or ""))


def run_verdict(call: Call, git: tool_git.Git, files: tool_files.Files) -> int:
    """The judges' verdict over the range; nothing and 0 for a range outside the shard (the same on both sides: no difference)."""
    if outside_shard(call.argument, git.env):
        return 0
    return verdict(call.side, call.argument, git.runner, git.env, files)


def run_update(call: Call, git: tool_git.Git, files: tool_files.Files) -> int:
    return update(call.side, git.runner, git.env, files)


def run_rows(call: Call, git: tool_git.Git, files: tool_files.Files) -> int:
    """`rows` runs the private `measure-rows` below, in a child process whose environment is the side's."""
    argv = [sys.executable, "-B", os.path.abspath(__file__), "measure-rows", call.argument]
    return git.runner.run(tool_process.Command(argv, environment(call.side, git.runner, git.env, files), cwd=ROOT))


CALLS = {"verdict": run_verdict, "update": run_update, "rows": run_rows}


def print_baselines(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    print("\n".join(BASELINES))
    return 0


def print_shard_fixtures(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    sys.stdout.write(shard_fixtures(files.read_text(argv[1]), parse_shard(argv[2])))
    return 0


def print_usage(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    print(__doc__, file=sys.stderr)
    return 2


def run_measure_rows(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    return measure_rows(argv[1], git, files)


def run_contract_call(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    return CALLS[argv[0]](cast(Call, parse(argv)), git, files)  # `entry` sent only an argv `parse` accepts here


def entry(argv: Sequence[str]) -> str:
    """Which entry `argv` names: `baselines`, the private `measure-rows DIR`, a contract call, or `usage` (off the shape)."""
    if list(argv) == ["baselines"]:
        return "baselines"
    if len(argv) == 2 and argv[0] == "measure-rows":
        return "measure-rows"
    if len(argv) == 3 and argv[0] == "shard-fixtures":
        return "shard-fixtures"
    return "call" if parse(argv) else "usage"


ENTRIES = {"baselines": print_baselines, "measure-rows": run_measure_rows, "shard-fixtures": print_shard_fixtures, "call": run_contract_call, "usage": print_usage}


def contract(argv: Sequence[str], git: tool_git.Git, files: tool_files.Files) -> int:
    """One contract call: `baselines`, the private `measure-rows DIR`, or `<verb> <side> [<argument>]`."""
    return ENTRIES[entry(argv)](argv, git, files)


def main(argv: Sequence[str]) -> int:
    """The composition root: this checkout's git (its runner and environment) and files."""
    try:
        return contract(argv, tool_git.Git.here(ROOT), tool_files.Files(tool_files.LocalDisk(), ROOT))
    except CouldNotMeasure as error:
        print(f"library-parity: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
