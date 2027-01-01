"""KILLER-FIRST: one mutant's run of a unittest suite, the test known to kill it asked before the rest.

    python3 killer_first.py <suite.py> <killers.tsv> <the mutant's name>

A suite run with `-f` stops at a mutant's first failing test, but reaches it in name order: half a minute of passing
tests a mutant, 1799 s of the script self-tests' 40-minute job for the coupling ratchet's 90 (Alert backtest #169). The
table names the killing test (`<mutant><TAB><Class.test>`), which is run alone first. It is a hint, never the verdict: a
mutant without a row, a row naming a test the suite no longer has, and a killer that passes all go on to the whole
suite, whose output and exit status are then the run's -- with a `killer: <mutant><TAB><Class.test>` line, the row to record.
The mutant reaches the suite as it did before, through the environment."""
from __future__ import annotations

import os
import re
import sys
from typing import Callable, Dict, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

Run = Callable[[Sequence[str]], Tuple[int, str]]
# `FAIL: test_x (__main__.Class.test_x)`, or before Python 3.11 `FAIL: test_x (__main__.Class)`
FAILING = re.compile(r"^(?:FAIL|ERROR): (?P<test>\w+) \(__main__\.(?P<case>\w+)", re.MULTILINE)


def table(text: str) -> Dict[str, str]:
    rows = (line.split("\t") for line in text.splitlines() if line and not line.startswith("#"))
    return {row[0]: row[1] for row in rows}


def killed_by(output: str) -> Optional[str]:
    """The first test of the suite the output shows failing, as `Class.test`; none when no test of it failed."""
    found = FAILING.search(output)
    return f"{found['case']}.{found['test']}" if found else None


def judged(run: Run, name: str, killer: Optional[str]) -> Tuple[int, str]:
    """The exit status and output of the mutant's run."""
    if killer:
        code, output = run(["-f", killer])
        if code != 0 and killed_by(output) == killer:  # a test the suite no longer has fails as a loader error, not as itself
            return code, output
    code, output = run(["-f"])
    found = killed_by(output) if code != 0 else None
    return code, output + (f"killer: {name}\t{found}\n" if found else "")


def main(argv: Sequence[str]) -> int:
    suite, killers, name = argv

    def run(arguments: Sequence[str]) -> Tuple[int, str]:
        code, out, err = machine.both([sys.executable, suite, *arguments])
        return code, out + err

    code, output = judged(run, name, table(Files.here().read_text(killers)).get(name))
    print(output, end="")
    return code


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
