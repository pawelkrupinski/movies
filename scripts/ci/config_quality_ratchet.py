"""THE DECLARATIVE-CONFIG QUALITY RATCHETS (the pre-push `configquality` check; CLAUDE.md, "Design rules": every language
but bash is ratcheted on the one limits table). Nix, Terraform and the Twirl templates' markup have no function to measure
(their `<script>`s are production JS, held by the JS/TS ratchet), so they are held to what a declarative file can grow
past -- the Python and JS/TS ratchets' engine (baseline_ratchet.py); no trailer adds a row (2026-12-16) and, a declarative file
being never exempt (CLAUDE.md, "The last gaps, closed"), no exception row keeps one: split the file, extract the clone.

  Length:       file-lines <file>
  Duplication:  copies <file>|<file>... (the copies of every clone group spanning exactly those files), clone-tokens

HELD is every tracked `.nix` and `.tf`, and the `.scala.html` under web/src/main/twirl/. A row only falls, and the fall is
recorded in the push making it (scripts/config-quality-report --update)."""
from __future__ import annotations

import os
import sys
from typing import Dict, Tuple

sys.path[:0] = [os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), name) for name in ("lib", "ratchets_lib")]  # scripts/lib, the library path
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import baseline_ratchet  # noqa: E402

TRAILERS: Dict[str, Tuple[str, ...]] = {"Length": ("file-lines",), "Duplication": ("copies", "clone-tokens")}
KINDS = tuple(kind for kinds in TRAILERS.values() for kind in kinds)
BASELINES = {"nix": "test/resources/nix-quality-baseline.tsv", "terraform": "test/resources/terraform-quality-baseline.tsv",
             "twirl": "test/resources/twirl-quality-baseline.tsv"}
UPDATE = "scripts/config-quality-report --update"
TITLES = {"nix": "Nix", "terraform": "Terraform", "twirl": "Twirl markup"}


def header(language: str) -> str:
    return f"""# THE {language.upper()} QUALITY BASELINE (scripts/config-quality-report --update writes it; scripts/ci/config_quality_ratchet.py
# holds every push touching {TITLES[language]} files to it). Every {TITLES[language]} file and clone set past a limit of
# test/resources/design-rules.tsv, frozen:
#   file-lines <file>                                                           Length:
#   copies <file>|<file>... (clone groups spanning exactly them), clone-tokens  Duplication:
# A row may only fall, and the push making a fall records it (--update, no trailer); NO trailer adds or raises one, nor a
# limit (2026-12-16), and no exception row keeps one (a declarative file is never exempt)."""


HINT = ("Split the file, extract the clone: no trailer adds a baseline row, and no exception row keeps a declarative file.")


def spec(language: str) -> baseline_ratchet.Spec:
    return baseline_ratchet.Spec(
        held=lambda part: True, trailers=TRAILERS, held_rows="every file past a limit", update_command=UPDATE, hint=HINT,
        header=header(language), baseline=BASELINES[language], tool=f"{language} quality", title=f"{language.upper()} QUALITY",
        unadmitted=KINDS)  # no trailer admits a rise (2026-12-16), and no exception row: a declarative file is never exempt


SPECS = {language: spec(language) for language in BASELINES}
