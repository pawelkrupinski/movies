#!/usr/bin/env python3
# script-test-reads: scripts/* .github/scripts/* .github/actions/* infra/bin/* android/scripts/* ios/scripts/*
"""fanout_lint.py (THE FAN-OUT LINT) over a scratch tree: it catches an ungoverned `xargs -P` and worker pool, passes
the governed ones and an allowed one, refuses a stale or unexplained allow row -- and finds this repository clean."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import fanout_lint  # noqa: E402

REPO = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, os.path.join(REPO, "scripts", "lib"))
from harness.cli_harness import scratch_git, scratch_repo  # noqa: E402
from seams.tool_files import Files  # noqa: E402
FILES = {
    "scripts/mutants-test.sh": 'seq 1 9 | xargs -P 4 -I{} bash -c "true"\n',
    "scripts/procs-test.sh": "ls | xargs --max-procs=8 -n1 true\n",
    "scripts/pool.py": "from concurrent.futures import ProcessPoolExecutor\nProcessPoolExecutor(4)\n",
    "scripts/ci/threads.py": "import concurrent.futures\nconcurrent.futures.ThreadPoolExecutor(8)\n",
    "scripts/governed-test.sh": 'seq 1 9 | "$REPO/scripts/gov-parallel" --job m -P 4 -I{} true\n',
    "scripts/governed.py": "with governed_workers('m', 4) as w, ThreadPoolExecutor(w) as pool:\n    pass\n",
    "scripts/continued-test.sh": "seq 1 9 | xargs -n1 \\\n    -P 4 true\n",
    "scripts/serial.sh": "seq 1 9 | xargs -n1 true  # one at a time\n",
    "scripts/commented.py": "# a ThreadPoolExecutor here would be wrong\n",
    "infra/bin/fetch": "import concurrent.futures\nconcurrent.futures.ThreadPoolExecutor(8)\n",
    "docs/elsewhere.sh": "seq 1 9 | xargs -P 9 true\n",
}
# One governed pool in a file does not govern another pool of the same file.
MIXED = ("with governed_workers('m', 4) as width, ThreadPoolExecutor(width) as pool:\n    pass\n"
         "with ThreadPoolExecutor(8) as other:\n    pass\n")
NESTED = "with governed_workers('m', 4) as width:\n    with ThreadPoolExecutor(width) as pool:\n        pass\n"
# `cmd &` per loop iteration, then `wait`: a pool by hand.
BACKGROUND_POOL = 'for f in a b c; do\n  work "$f" &\ndone\nwait\n'
BACKGROUND_FILES = {
    "scripts/handmade-test.sh": BACKGROUND_POOL,
    "scripts/one-daemon.sh": 'server &\nwait\n',
    "scripts/no-wait.sh": 'for f in a b; do\n  work "$f" &\ndone\n',
    "scripts/quoted-loop.sh": "bash -c 'while :; do sleep 1; done' &\nwait\n",
    "scripts/loop-in-background.sh": 'for f in a b; do\n  work "$f"\ndone > log 2>&1 &\nwait\n',
    "scripts/and-and.sh": 'for f in a b; do\n  work "$f" &&\n  more "$f"\ndone\nwait\n',
}


def lint(files: dict[str, str], allow: str = "") -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as root:
        for rel, body in {**files, **({fanout_lint.ALLOW: allow} if allow else {})}.items():
            os.makedirs(os.path.dirname(os.path.join(root, rel)), exist_ok=True)
            with open(os.path.join(root, rel), "w") as f:
                f.write(body)
        scratch_git(scratch_repo(root), "add", "-A")
        return subprocess.run([sys.executable, "-I", "-B", os.path.join(HERE, "fanout_lint.py"), "--root", root],
                              capture_output=True, text=True)


class FanoutLintTest(unittest.TestCase):
    def test_it_catches_every_ungoverned_fanout_and_only_those(self) -> None:
        r = lint(FILES)
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        caught = sorted({line.split(":", 1)[0] for line in r.stdout.splitlines()})
        self.assertEqual(caught, ["infra/bin/fetch", "scripts/ci/threads.py", "scripts/continued-test.sh",
                                  "scripts/mutants-test.sh", "scripts/pool.py", "scripts/procs-test.sh"])
        self.assertIn("scripts/gov-parallel", r.stdout, "it says how to fix an xargs -P")

    def test_one_governed_pool_does_not_govern_another_in_the_same_file(self) -> None:
        r = lint({"scripts/mixed.py": MIXED})
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        self.assertEqual(["scripts/mixed.py:3"], [line.rsplit(": ", 1)[0] for line in r.stdout.splitlines()
                                                  if "scripts/mixed.py" in line][:1])
        self.assertEqual(0, lint({"scripts/nested.py": NESTED}).returncode)

    def test_a_background_job_per_loop_iteration_then_wait_is_a_pool(self) -> None:
        r = lint(BACKGROUND_FILES)
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        self.assertEqual(["scripts/handmade-test.sh:2"], [line.split(": ", 1)[0] for line in r.stdout.splitlines()
                                                          if line.startswith("scripts/")])
        why = "a race under test: four racers contend for one lock, the point of the test"
        self.assertEqual(0, lint({"scripts/handmade-test.sh": BACKGROUND_POOL}, f"allow\tscripts/handmade-test.sh\t2026-11-25\t{why}\n").returncode)

    def test_an_allowed_pool_passes_and_a_stale_row_fails(self) -> None:
        ok = {"infra/bin/fetch": FILES["infra/bin/fetch"]}
        why = "network-bound: HTTP fetches, the laptop only waits"
        self.assertEqual(lint(ok, f"allow\tinfra/bin/fetch\t2026-11-25\t{why}\n").returncode, 0)
        stale = lint(ok, f"allow\tinfra/bin/fetch\t2026-11-25\t{why}\nallow\tscripts/gone.py\t2026-11-25\t{why}\n")
        self.assertEqual(stale.returncode, 1)
        self.assertIn("scripts/gone.py: within its rule now", stale.stdout)

    def test_findings_over_texts_name_a_fanout_and_a_stale_allow_without_reading_files(self) -> None:
        pool = FILES["scripts/pool.py"]
        found = fanout_lint.findings_over({"scripts/pool.py": pool, "scripts/serial.sh": FILES["scripts/serial.sh"]},
                                          {"scripts/serial.sh": "x"})
        self.assertTrue(any(f.startswith("scripts/pool.py") for f in found))
        self.assertTrue(any("scripts/serial.sh: within its rule now" in f for f in found))
        self.assertEqual([], fanout_lint.findings_over({"scripts/serial.sh": FILES["scripts/serial.sh"]}, {}))

    def test_files_are_read_through_the_files_it_is_given(self) -> None:
        files = Files.in_memory("/r")
        files.write_text("/r/scripts/pool.py", FILES["scripts/pool.py"])
        files.write_text("/r/scripts/serial.sh", FILES["scripts/serial.sh"])
        found = fanout_lint.findings(files, "/r", ["scripts/pool.py", "scripts/serial.sh", "scripts/gone.py"], {})
        self.assertEqual(["scripts/pool.py"], [f.split(":")[0] for f in found])  # the pool only: the serial xargs and the gone file pass
        self.assertEqual({}, fanout_lint.read_allow(files, "/r"))

    def test_an_allow_row_without_a_real_why_or_date_is_malformed(self) -> None:
        r = lint({"infra/bin/fetch": FILES["infra/bin/fetch"]}, "allow\tinfra/bin/fetch\t2026-11-25\tneeded\n")
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        undated = lint({"infra/bin/fetch": FILES["infra/bin/fetch"]}, "allow\tinfra/bin/fetch\tsoon\tnetwork-bound: HTTP fetches, the laptop only waits\n")
        self.assertEqual(undated.returncode, 2, undated.stdout + undated.stderr)

    def test_an_allow_row_with_a_generic_why_is_refused(self) -> None:
        for why in ("this pool is too complex and needed for now by the fetcher of the repository",
                    "network-bound: this is complex and needed for now by the fetcher pool"):
            r = lint({"infra/bin/fetch": FILES["infra/bin/fetch"]}, f"allow\tinfra/bin/fetch\t2026-11-25\t{why}\n")
            self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
            self.assertIn("is generic", r.stdout + r.stderr)

    def test_this_repository_is_clean(self) -> None:
        r = subprocess.run([sys.executable, "-I", "-B", os.path.join(HERE, "fanout_lint.py"), "--root", REPO],
                           capture_output=True, text=True)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)


if __name__ == "__main__":
    unittest.main()
