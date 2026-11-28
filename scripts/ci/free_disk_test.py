"""free_disk.py's cases, on a fake machine and an in-memory disk."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import free_disk as fd  # noqa: E402
from seams.tool_files import Files  # noqa: E402

GB = 1 << 30
ENV = {"GITHUB_STEP_SUMMARY": "/summary", "GITHUB_WORKSPACE": "/ws", "RUNNER_TEMP": "/tmp/r"}


class Fake:
    def __init__(self, available_gb: Sequence[float], clocks: Sequence[float] = (0, 7)) -> None:
        self.available_gb, self.clocks = list(available_gb), list(clocks)
        self.commands: List[List[str]] = []
        self.log: List[str] = []

    def machine(self, julia: Sequence[str] = ()) -> fd.Machine:
        return fd.Machine(lambda path: int(self.available_gb.pop(0) * GB), lambda argv: self.commands.append(list(argv)) or 0,
                          lambda pattern: list(julia), lambda: self.clocks.pop(0), self.log.append)


class FreeTest(unittest.TestCase):
    def free(self, fake: Fake, enough: str = "", julia: Sequence[str] = ()) -> Files:
        files = Files.in_memory()
        fd.free({**ENV, "FREE_DISK_ENOUGH_GB": enough}, fake.machine(julia), files)
        return files

    def test_a_runner_with_room_loses_nothing(self) -> None:
        fake = Fake([86, 86])
        files = self.free(fake)
        self.assertEqual([], fake.commands)
        self.assertEqual(["free disk on /: 86 GB, enough -- nothing removed", "free disk on /: 86 GB -> 86 GB in 7 s"], fake.log)
        self.assertEqual("free-disk: 86 GB -> 86 GB free on / (7 s)\n", files.read_text("/summary"))

    def test_a_short_runner_loses_the_toolchains_and_the_docker_images(self) -> None:
        fake = Fake([14, 40])
        self.free(fake, julia=["/usr/local/julia1.10"])
        self.assertEqual(["sudo", "rm", "-rf"], fake.commands[0][:3])
        self.assertIn("/usr/local/lib/android", fake.commands[0])
        self.assertEqual("/usr/local/julia1.10", fake.commands[0][-1])
        self.assertEqual(["docker", "image", "prune", "--all", "--force"], fake.commands[1])
        self.assertEqual("free disk on /: 14 GB -> 40 GB in 7 s", fake.log[-1])

    def test_the_threshold_is_the_environments(self) -> None:
        fake = Fake([50, 50])
        self.free(fake, enough="60")
        self.assertEqual(2, len(fake.commands))

    def test_gigabytes_round_up_as_df_does(self) -> None:
        self.assertEqual(15, fd.gigabytes(fd.Machine(lambda p: 14 * GB + 1, lambda a: 0, lambda g: [], lambda: 0, print)))


class SamplerTest(unittest.TestCase):
    MEMINFO = "MemTotal:       16000000 kB\nMemFree: 1 kB\nMemAvailable:   10000000 kB\nSwapTotal: 0 kB\n"

    def test_memory_in_use_is_total_less_available(self) -> None:
        self.assertEqual(5859, fd.memory_in_use_mb(self.MEMINFO))

    def test_a_pass_keeps_the_highest_memory_and_the_least_disk(self) -> None:
        self.assertEqual((5859, 100), fd.sample_once(5000, 100, self.MEMINFO, 400))
        self.assertEqual((9000, 100), fd.sample_once(9000, 500, self.MEMINFO, 100))
        self.assertEqual((5859, 500), fd.sample_once(0, 500, self.MEMINFO, None))

    def test_the_least_free_space_of_the_filesystems_in_megabytes(self) -> None:
        sizes = {"/": 3 << 30, "/ws": (2 << 30) + 1}
        machine = fd.Machine(lambda path: sizes[path], lambda a: 0, lambda g: [], lambda: 0, print)
        self.assertEqual(2049, fd.least_free_mb(machine, ["/", "/ws"]))

    def test_the_sampler_rewrites_the_peaks_file_each_pass(self) -> None:
        files, slept = Files.in_memory(), []
        files.write_text("/proc/meminfo", self.MEMINFO)
        machine = fd.Machine(lambda path: 5 << 30, lambda a: 0, lambda g: [], lambda: 0, print)
        fd.sample("/tmp/r/runner-peaks", ENV, machine, files, slept.append, rounds=2)
        self.assertEqual("peak_mem_mb=5859\nmin_free_disk_mb=5120\n", files.read_text("/tmp/r/runner-peaks"))
        self.assertEqual([5, 5], slept)


if __name__ == "__main__":
    unittest.main()
