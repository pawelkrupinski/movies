#!/usr/bin/env python3
# Purpose: The CI timings poller as monitoring-1 runs it: an App token minted, then one pass of timings_poller.py
"""THE CI TIMINGS POLLER ON MONITORING-1 (infra/nix/modules/roles/ci-timings-poller.nix runs it every few minutes): an
installation token of the kinowo-lander GitHub App is minted from the App's key (the systemd credential scheduled
dispatch reads too: scheduled_dispatch_parts/dispatch_github.py's GitHub), put where gh and ci_trends read a token
(GH_TOKEN), and one pass of scripts/ci/timings_poller.py runs with the remaining arguments. A token is minted per
pass (a pass is minutes; a token lives an hour). A token that cannot be minted is a journal line, never a failed unit:
the poller's own gauges stop and its lag shows it (timings_poller.py's header).

  ci_timings_poller_host.py --app-id ID --key-file PATH -- <timings_poller.py arguments>"""
from __future__ import annotations

import argparse
import os
import sys
from typing import Optional, Sequence

HERE = os.path.dirname(os.path.realpath(__file__))
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(HERE)))
sys.path.insert(0, os.path.join(HERE, "scheduled_dispatch_parts"))
sys.path.insert(0, os.path.join(ROOT, "scripts", "ci"))
import ci_machine  # noqa: E402
import timings_poller  # noqa: E402
from dispatch_github import GitHub  # noqa: E402


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(description="Mint the App's token, then run one CI timings poller pass.")
    parser.add_argument("--app-id", required=True)
    parser.add_argument("--key-file", required=True, help="the App's private key (the systemd credential)")
    parser.add_argument("--repo", required=True)
    parser.add_argument("rest", nargs=argparse.REMAINDER, help="timings_poller.py's arguments, after --")
    args = parser.parse_args(argv)
    try:
        ci_machine.environment()["GH_TOKEN"] = GitHub(args.repo, args.app_id, args.key_file).token()
    except Exception as error:  # noqa: BLE001 -- said, and tried next pass
        print("ci-timings-poller: no GitHub token: %s: %s" % (type(error).__name__, error))
        return 0
    return timings_poller.main(["--repo", args.repo, *[a for a in args.rest if a != "--"]])


if __name__ == "__main__":
    sys.exit(main())
