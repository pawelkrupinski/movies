#!/usr/bin/env python3
"""THE ONE SLEEP RULE (the owner, 2026-12-02; run by `scripts/nosync-report --check`, the pre-push `nosync` check): movies' entry
to the shared library's `ratchets.sleep_rule` (vendor/ratchets), which holds every file that sleeps to an exception row in the
registry's `sleep-table` (test/resources/sleep-exceptions.tsv) and the concurrency table's rows (`concurrency-table`,
test/resources/concurrency-exceptions.tsv) to the design exemptions' format and lint.

  sleep_rule.py --check [--range A..B]...   the tree against the rows (exit 1)"""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # the entry beside it, under `python3 -I` too
import design_entry  # noqa: E402

sleep_table = design_entry.library("sleep_rule").sleep_table
concurrency_table = design_entry.library("sleep_rule").concurrency_table

if __name__ == "__main__":
    sys.exit(design_entry.library("sleep_rule").main(sys.argv[1:]))
