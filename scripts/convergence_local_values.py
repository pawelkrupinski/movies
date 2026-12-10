"""THE VALUES of scripts/convergence_local.py: its command line read and refused, the suites, the bounds its environment
sets, where a laid pair lives and what a failed exec exits with. No IO here (the home directory is a parameter)."""
from __future__ import annotations

import os
from dataclasses import dataclass
from typing import Optional, Sequence, Tuple

FLAG = "--i-need-a-local-leg"
SUITES = {"pl": "convergencePoland", "de": "convergenceGermany", "uk": "convergenceUk", "us": "convergenceUs",
          "es": "convergenceSpain"}
FASTER_TOOLS = """  Which takes a change moves:  scripts/identity-slice (--ref A --ref B, --batch, --explain), seconds per listing
  The whole corpus, base vs head: scripts/identity-measure (CI, ~8 min, LANDABLE / NOT LANDABLE)
"""


@dataclass(frozen=True)
class Invocation:
    local_leg: bool
    code: str
    suite: str


def parse_invocation(argv: Sequence[str]) -> Invocation:
    """The flag, the country code and the sbt alias (the country's suite unless one is given)."""
    args = [a for a in argv if a != FLAG]
    code = args[0] if args else ""
    alias = args[1] if len(args) > 1 else ""
    return Invocation(FLAG in argv, code, alias or SUITES.get(code, ""))


def refusal_of(invocation: Invocation) -> Optional[str]:
    """The stderr text refusing the run, None when it may go on."""
    if invocation.code not in SUITES:
        return f"usage: scripts/convergence-local.sh {FLAG} <pl|de|uk|us|es> [sbt alias]"
    if not invocation.local_leg:
        return ("convergence-local: refused -- a local leg runs tens of minutes and loads the whole machine.\n"
                f"{FASTER_TOOLS}  Only the pipeline itself (scrape, enrichment, projection) needs a leg: add {FLAG}.")
    return None


def corpus_patterns(code: str) -> Tuple[str, str]:
    return f"*-{code}.json*", f"*-{code}-sample.json*"


def pair_directory(laid: str, laid_is_directory: bool, cache: str, home: str) -> str:
    """A laid fixtures directory as it is, else the recording run's pair in the identity cache."""
    if laid_is_directory:
        return laid
    root = cache or os.path.join(home, ".cache", "kinowo-identity")
    return os.path.join(root, "recordings", laid, "pair", "test", "resources", "fixtures")


def database_name(given: str, code: str, pid: int) -> str:
    return given or f"kinowo_conv_{code}_{pid}"


def mongo_wait_seconds(setting: str) -> int:
    return int(setting or "120")


def sbt_timeout_seconds(setting: str) -> float:
    return float(setting or str(6 * 3600))


def shown_stderr(quiet_errors: bool, stderr: str) -> str:
    return "" if quiet_errors else stderr


def stdout_if_ok(code: int, stdout: str) -> Optional[str]:
    return stdout if code == 0 else None


def exec_failure_code(error: OSError) -> int:
    """sh's: 127 where the program was not found, 126 where it could not be run."""
    return 127 if isinstance(error, FileNotFoundError) else 126
