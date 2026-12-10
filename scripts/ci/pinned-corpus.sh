#!/bin/sh
# Purpose: The pinned recording's scrape corpus for the e2e rows and a local run: the plan of pins, or one country's corpus fetched
# The name ci.yml's `scope` and `e2e (recorded-*)` rows run: scripts/ci/pinned_corpus.py is the tool (its header says what it does).
exec python3 -B "$(dirname "$0")/pinned_corpus.py" "$@"
