#!/usr/bin/env python3
"""PACK A COUNTRY'S CORPUS (.github/workflows/country-convergence-leg.yml, "Pack <country>'s corpus"; a `run:` block until
2026-11-28). The corpus, its baseline and the sample pair travel in ONE archive, scrape-archive/scrapes-CODE.tar.gz: they are
captured from a single connection at a single instant and only mean anything together (the convergence band compares this run's
coverage of the corpus against what prod had achieved on that same repertoire, so a corpus beside a staler baseline would compare
two different days). A missing one of the six fails the step. Prod's inputs beside them (its pins, filed family answers, accepted
listings, TMDB store, question memory, venue pages: ProdIdentityInputs, ProdListings, ProdLookupInputs, ProdRetained) are packed
when the recorder read them, which it does not fail the corpus over: the live drift check's whole resolve reads them.

  pack_corpus.py CODE"""
from __future__ import annotations

import os
import sys
from typing import Callable, List, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

CORPUS = "test/resources/fixtures/corpus"
REQUIRED = ["cinema-scrapes-{c}.json.gz", "prod-coverage-{c}.json", "prod-films-{c}.json.gz", "cinema-scrapes-{c}-sample.json.gz",
            "prod-coverage-{c}-sample.json", "prod-films-{c}-sample.json.gz"]
OPTIONAL = ["prod-pins-{c}.json", "prod-family-answers-{c}.json.gz", "prod-listings-{c}.json.gz", "prod-lookups-{c}.json.gz",
            "prod-retained-{c}.json.gz"]


def archive_command(code: str, files: Files) -> List[str]:
    required = [f"{CORPUS}/{name.format(c=code)}" for name in REQUIRED]
    present = [path for path in (f"{CORPUS}/{name.format(c=code)}" for name in OPTIONAL) if files.is_file(path)]
    return ["tar", "-czf", f"scrape-archive/scrapes-{code}.tar.gz", *required, *present]


def pack(code: str, files: Files, run: Callable[[Sequence[str]], int]) -> int:
    files.make_directories("scrape-archive")
    status = run(archive_command(code, files))
    return status if status != 0 else run(["ls", "-l", "scrape-archive/"])


def main() -> int:
    """The composition root: the disk and the processes."""
    return pack(sys.argv[1], Files.here(), lambda argv: ci_machine.run(argv).returncode)


if __name__ == "__main__":
    sys.exit(main())
