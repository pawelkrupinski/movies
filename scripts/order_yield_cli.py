#!/usr/bin/env python3
# Purpose: The composition root of Order independence's plan: wires the real GitHub into order_yield.main
"""scripts/order_yield_cli.py's entry (order_yield.py holds the plan; this wires its real GitHub)."""
from __future__ import annotations

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import code_reports  # noqa: E402
import order_yield  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from vcs import tool_github  # noqa: E402

if __name__ == "__main__":
    sys.exit(order_yield.main(sys.argv[1:], dict(machine.environment()), tool_github.GitHub.here(Files(LocalDisk(), code_reports.TOOLS))))
