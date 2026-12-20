#!/usr/bin/env python3
"""THE FILE-LEVEL QUALITY REPORT's entry (scripts/mobile-quality-report: Swift and Kotlin, scripts/config-quality-report: Nix,
Terraform and Twirl markup): the library's gate (ratchets.file_quality, configured by ratchets.tsv's `quality-language` rows; the
limits are test/resources/design-rules.tsv's) under the command line the pre-push hook and `scripts/ratchet-diff` call it by:

  --check [--language L]... [--range A..B]...   held rows against the baselines (exit 1)
  --update [--language L]...                    the baselines rewritten from the measure
  [--language L]... --out DIR                   each language's `<L>-over-limit.tsv` (its limits and the held rows past them) in DIR

L defaults to the languages the entry serves. Exit 0; 1 on a violation; 2 on an error (lizard, for Swift and Kotlin, is the
pinned one: scripts/mobile-quality-report runs this under its venv)."""
from __future__ import annotations

import argparse
import os
import sys
from typing import List

sys.path[:0] = [os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), name) for name in ("lib", "ratchets_lib")]
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # ratchet_report_cli beside it
import ratchets_path  # noqa: E402
from code_tools import quality_report  # noqa: E402
import ratchet_report_cli  # noqa: E402
from seams import tool_files  # noqa: E402

ratchets_path.enable()
from ratchets import file_quality, gate_run, quality_languages, rules_table, tool_git  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402


def parse(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog="file-quality-report", description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    quality_report.ratchet_arguments(parser)  # --check, --update, --range, --out
    parser.add_argument("--language", action="append", default=[])
    parser.add_argument("--served", required=True, help="the languages this entry serves, comma separated (its wrapper's)")
    return parser.parse_args(argv)


def write_over_limit(git: tool_git.Git, checkout: Checkout, files: tool_files.Files, out: str, languages: str) -> int:
    """Each selected language's limits and held rows past them, as `scripts/ratchet-diff --measure` reads them (`files` writes them)."""
    pinned = checkout.registry.setting("lizard-version")
    rules = rules_table.load(checkout.files, checkout.registry.setting("design-rules"))
    for row in file_quality.selected(checkout.registry, languages):
        rows = file_quality.MEASURES[row.name](row, file_quality.sources_of(git, checkout, row), lambda: file_quality.installed_lizard(pinned))
        ratchet_report_cli.write_over_limit(files, out, row.name, file_quality.spec_for(checkout.registry, row),
                                            ratchet_report_cli.over_limit(rows, quality_languages.limits_of(rules.limit, row.name)))
    return 0


def main(argv: List[str]) -> int:
    args = parse(argv)
    languages = ",".join(args.language or args.served.split(","))
    if args.ratchet:
        return file_quality.main([args.ratchet, "--languages", languages, *[word for r in args.range for word in ("--range", r)]])
    if not args.out:
        print("file-quality-report: --check, --update or --out DIR", file=sys.stderr)
        return 2
    files = tool_files.Files.here()  # the composition root: where the rows are written
    return gate_run.run_in("file quality", argparse.Namespace(root="."), lambda git, checkout, _: write_over_limit(git, checkout, files, args.out, languages))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
