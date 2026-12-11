#!/usr/bin/env python3
"""agent_procs_core.with_cwds: the `ps` table's processes, each given the cwd `lsof -Fpn` named for its pid."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import agent_procs_core as core  # noqa: E402

PS = "  10     1  2048  0:01.00  05:00 /bin/sh -c sbt\n  11    10  4096  0:02.00  04:00 java -jar x\njunk\n"


class WithCwdsTest(unittest.TestCase):
    def test_each_process_gets_the_cwd_listed_under_its_pid(self) -> None:
        found = core.with_cwds(PS, "p10\nn/work/a\np11\nn/work/b\n")
        self.assertEqual({10: "/work/a", 11: "/work/b"}, {pid: p.cwd for pid, p in found.items()})

    def test_a_cwd_of_a_pid_the_table_lacks_is_dropped_and_a_process_without_one_keeps_none(self) -> None:
        found = core.with_cwds(PS, "p99\nn/elsewhere\np11\nn/work/b\n")
        self.assertEqual({10: None, 11: "/work/b"}, {pid: p.cwd for pid, p in found.items()})
        self.assertEqual("java -jar x", found[11].command)


class OrphansOfTest(unittest.TestCase):
    def test_a_watcher_is_orphaned_when_its_claude_pid_is_gone_or_is_no_claude(self) -> None:
        import agent_procs_watchers as watchers
        table = core.with_cwds("  1     0  1  0:01.00  05:00 claude\n  2     1  1  0:01.00  05:00 bash\n  3  1  1  0:01.00  05:00 tail -f\n"
                               "  4  1  1  0:01.00  05:00 tail -f\n  5  1  1  0:01.00  05:00 tail -f\n", "")
        candidates = {pid: table[pid] for pid in (3, 4, 5)}
        environments = {3: {"CLAUDE_PID": "1", "CLAUDE_CODE_SESSION_ID": "s3"}, 4: {"CLAUDE_PID": "2"},
                        5: {"CLAUDE_PID": "99", "CLAUDE_CODE_SESSION_ID": "s5"}}
        found = watchers.orphans_of(candidates, environments, table)
        self.assertEqual([(4, "?"), (5, "s5")], [(p.pid, session) for p, session in found])


if __name__ == "__main__":
    unittest.main()
