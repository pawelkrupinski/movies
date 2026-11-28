#!/usr/bin/env python3
"""scripts/ci/machine-id.sh, black-box (cli_harness): one `machine:` line and one metrics line, from a fixed /proc and
/sys, and exit 0 when it can read nothing at all. Ported from machine-id-test.sh case for case; the same cases hold
the shell tool and its Python rewrite. Run: python3 scripts/ci/machine_id_test.py"""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import Any, Dict, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

CPUINFO = ("processor\t: 0\nmodel name\t: AMD EPYC 7763 64-Core Processor\nflags\t\t: fpu sse avx2\nprocessor\t: 1\n"
           "model name\t: AMD EPYC 7763 64-Core Processor\n")
SYSCTL = """case "$2" in
  machdep.cpu.brand_string) echo 'Apple M1 (Virtual)' ;;
  hw.ncpu) echo 3 ;;
  hw.memsize) echo 7516192768 ;;
  *) exit 1 ;;
esac
"""


class MachineIdTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/ci/machine_id.py", "scripts/ci/machine-id.sh")

    def setUp(self) -> None:
        super().setUp()
        self.write("proc/cpuinfo", CPUINFO)
        self.write("proc/meminfo", "MemTotal:       16374100 kB\n")
        self.write("proc/sys/kernel/osrelease", "6.8.0-1017-azure\n")
        self.write("proc/self/cgroup", "0::/job\n")
        self.write("sys/fs/cgroup/job/cpu.max", "max 100000\n")
        self.write("sys/fs/cgroup/job/memory.max", "17179869184\n")
        self.write("sys/class/dmi/id/product_name", "Virtual Machine\n")
        self.write("sys/class/dmi/id/sys_vendor", "Microsoft Corporation\n")
        self.metrics = self.path("m.jsonl")

    def machine(self, proc: Optional[str] = None, sys_root: Optional[str] = None, out: Optional[str] = None,
                **env: str) -> cli_harness.Done:
        return self.run_tool(env={"PROC_ROOT": proc or self.path("proc"), "SYS_ROOT": sys_root or self.path("sys"),
                                  "MACHINE_ID_NO_NETWORK": "1", "CI_METRICS_FILE": out or self.metrics, **env})

    def line(self, path: Optional[str] = None) -> Dict[str, Any]:
        with open(path or self.metrics) as f:
            return dict(json.loads(f.read()))

    def test_one_machine_line_and_the_fields_of_a_fixed_proc_and_sys(self) -> None:
        done = self.machine(RUNNER_NAME='GitHub "Actions" 7', ImageOS="ubuntu24", ImageVersion="20251020.1",
                            RUNNER_ENVIRONMENT="github-hosted")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(1, sum(1 for line in done.stdout.splitlines() if line.startswith("machine: {")))
        m = self.line()
        self.assertEqual(("AMD EPYC 7763 64-Core Processor", 2), (m["cpu_model"], m["cores"]))
        self.assertEqual(("ubuntu24", "20251020.1"), (m["image"], m["image_version"]))
        self.assertEqual('GitHub "Actions" 7', m["runner_name"])
        self.assertEqual(15990, m["mem_mb"])
        self.assertEqual(("max 100000", "17179869184"), (m["cgroup_cpu_max"], m["cgroup_mem_max"]))
        self.assertEqual(("6.8.0-1017-azure", "Virtual Machine"), (m["kernel"], m["product"]))
        self.assertEqual(12, len(m["cpu_flags_hash"]))
        self.assertEqual("machine: " + self.read("m.jsonl").strip(), done.stdout.strip())

    def test_nothing_readable_still_exits_zero(self) -> None:
        done = self.machine(proc="/nonexistent", sys_root="/nonexistent", out=self.path("n.jsonl"))
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("machine", self.line(self.path("n.jsonl"))["kind"])

    def test_the_metrics_file_is_appended_to(self) -> None:
        self.machine()
        self.machine()
        self.assertEqual(2, len(self.read("m.jsonl").splitlines()))

    def test_macos_has_no_proc_and_sysctl_answers(self) -> None:
        self.fakes.script("sysctl", SYSCTL)
        done = self.machine(proc="/nonexistent", sys_root="/nonexistent", out=self.path("mac.jsonl"))
        self.assertEqual(0, done.code, done.output)
        m = self.line(self.path("mac.jsonl"))
        self.assertEqual(("Apple M1 (Virtual)", 3, 7168), (m["cpu_model"], m["cores"], m["mem_mb"]))


if __name__ == "__main__":
    unittest.main()
