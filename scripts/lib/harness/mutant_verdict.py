"""THE VERDICT ON ONE MUTANT of a `*_mutation_test.py`: the mutant's test run (`python3 <test> -f`) has exactly two
honest outcomes, and everything else is a broken run that fails the mutation test loudly instead of being read as one.

  killed     the run FAILED: unittest's own `FAILED (...)` summary (an assertion or an error the mutant caused)
  survived   the run PASSED with every test run: exit 0 and no skipped test

A run that exited by a signal (a timeout raises in the caller's subprocess.run), one whose output has no unittest summary, and one that exited 0 with a test
SKIPPED (a leg whose tools were not there when the child looked: node, npm; `skipUnless` passes silently) is
`UnjudgedMutant`: a skipped test asserts nothing, so it can neither kill a mutant nor prove one survived, and calling
it survived (or killed) would report the machine's state as the test's quality."""
from __future__ import annotations

import re
SKIPPED = re.compile(r"^OK \(.*\bskipped=\d+", re.MULTILINE)
FAILED = re.compile(r"^FAILED \(", re.MULTILINE)


class UnjudgedMutant(AssertionError):
    """The run says nothing about the mutant: the mutation test is broken, not the mutant's test."""


def survived(name: str, code: int, output: str, *, skips_allowed: bool = False) -> bool:
    """True when the mutant survived, False when it was killed; `UnjudgedMutant` for a broken run. `skips_allowed`:
    the caller knows the tools of a leg are absent here and skipped that leg's mutants itself."""
    tail = output[-1500:]
    if code < 0:
        raise UnjudgedMutant(f"{name}: the test run died of signal {-code}, no verdict:\n{tail}")
    if code != 0:
        if not FAILED.search(output):
            raise UnjudgedMutant(f"{name}: the test run exited {code} with no unittest summary, no verdict:\n{tail}")
        return False
    if SKIPPED.search(output) and not skips_allowed:
        raise UnjudgedMutant(f"{name}: the test run skipped tests (they asserted nothing), no verdict:\n{tail}")
    return True

