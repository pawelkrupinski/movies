#!/usr/bin/env python3
"""Which machine this job ran on, as a log line and a metrics line
Which machine this job ran on, as one `machine: {json}` line in the log and one {"kind":"machine",...} line in the
job's metrics file ($CI_METRICS_FILE, default $RUNNER_TEMP/ci-metrics/metrics.jsonl), which the job's telemetry
step uploads as its ci-metrics artifact (.github/actions/job-telemetry, scripts/ci/ci_trends.py). It lets
`ci-timings report --by cpu-model` tell a slow run from slow hardware.

  machine-id.sh            # print the line and append it to the metrics file

NEVER FAILS: every probe falls back to an empty field, and the script exits 0 whatever happens. The one network
probe (Azure's instance metadata, for the region) has a 1 s ceiling.

PROC_ROOT, SYS_ROOT and MACHINE_ID_NO_NETWORK=1 stand in for /proc, /sys and the metadata call, for a test.
Tests: scripts/ci/machine_id_test.py."""
from __future__ import annotations

import hashlib
import json
import os
import re
import sys
from dataclasses import dataclass
from typing import Callable, List, Mapping, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

AZURE_REGION = "http://169.254.169.254/metadata/instance/compute/location?api-version=2021-02-01&format=text"
PROBE_FAILED = '{"kind":"machine","error":"probe failed"}'
Reader = Callable[[str], str]
Asker = Callable[[List[str]], str]


def js(value: str) -> str:
    """A string field: control characters dropped (JSON escapes the backslash and the quote)."""
    return re.sub(r"[\x00-\x1f]", "", value)


def number(value: str) -> Optional[float]:
    """A JSON number, or null: digits and dots only."""
    return None if not value or re.search(r"[^0-9.]", value) else float(value) if "." in value else int(value)


def field(text: str, key: str) -> str:
    """The value of the first `key: value` line of a /proc file, as awk -F': *' read it."""
    for line in text.splitlines():
        if line.startswith(key):
            parts = re.split(": *", line)
            return parts[1] if len(parts) > 1 else ""
    return ""


def processor_count(cpuinfo: str) -> str:
    """`grep -c '^processor'`: the count, nothing when there is no file."""
    return str(sum(1 for line in cpuinfo.splitlines() if line.startswith("processor"))) if cpuinfo else ""


def first_line(text: str) -> str:
    return text.split("\n", 1)[0]


def cgroup_path(text: str) -> str:
    """The first `...::<path>` line's path (a v2 cgroup's one line)."""
    for line in text.splitlines():
        if "::" in line:
            return line.split("::")[1]
    return ""


def limit(read: Reader, root: str, group: str, name: str) -> str:
    return first_line(read(f"{root}/fs/cgroup{group}/{name}")) or first_line(read(f"{root}/fs/cgroup/{name}"))


def mem_total_kb(meminfo: str) -> int:
    for line in meminfo.splitlines():
        if line.startswith("MemTotal:"):
            return kilobytes((line.split() + ["", ""])[1])
    return 0


def kilobytes(value: str) -> int:
    return int(value) if value.isdigit() else 0


@dataclass(frozen=True)
class Facts:
    cpu_model: str
    cores: str
    flags_hash: str
    mem_kb: int
    kernel: str
    arch: str
    cpu_max: str
    mem_max: str
    disk_kb: int
    free_kb: int
    virt: str
    product: str
    vendor: str
    region: str


def machine_json(facts: Facts, env: Mapping[str, str]) -> str:
    """The `machine` line: the runner's environment and what was probed, in the order the shell tool wrote it."""
    record = {
        "kind": "machine", "runner_name": js(env.get("RUNNER_NAME", "")), "runner_os": js(env.get("RUNNER_OS", "")),
        "hosted": js(env.get("RUNNER_ENVIRONMENT", "")), "arch": js(env.get("RUNNER_ARCH") or facts.arch),
        "image": js(env.get("ImageOS", "")), "image_version": js(env.get("ImageVersion", "")),
        "cpu_model": js(facts.cpu_model), "cores": number(facts.cores), "cpu_flags_hash": js(facts.flags_hash),
        "mem_mb": facts.mem_kb // 1024, "disk_gb": facts.disk_kb // 1048576, "disk_free_gb": facts.free_kb // 1048576,
        "kernel": js(facts.kernel), "cgroup_cpu_max": js(facts.cpu_max), "cgroup_mem_max": js(facts.mem_max),
        "virt": js(facts.virt), "product": js(facts.product), "vendor": js(facts.vendor), "region": js(facts.region),
    }
    return json.dumps(record, separators=(",", ":"), ensure_ascii=False)


def flags_digest(flags: str) -> str:
    return hashlib.sha256(flags.encode()).hexdigest()[:12] if flags else ""


def wants_region(env: Mapping[str, str], vendor: str) -> bool:
    return not env.get("RUNNER_REGION") and env.get("MACHINE_ID_NO_NETWORK") != "1" and vendor == "Microsoft Corporation"


def gather(env: Mapping[str, str], read: Reader, ask: Asker) -> Facts:
    """Every probe, each falling back to an empty field: /proc and /sys through `read`, commands through `ask`."""
    proc, sysroot = env.get("PROC_ROOT", "/proc"), env.get("SYS_ROOT", "/sys")
    cpuinfo = read(f"{proc}/cpuinfo")
    cpu_model, cores = field(cpuinfo, "model name"), processor_count(cpuinfo)
    mem_kb = mem_total_kb(read(f"{proc}/meminfo"))
    brand = "" if cpu_model else ask(["sysctl", "-n", "machdep.cpu.brand_string"])
    if brand:
        cpu_model, cores, mem_kb = brand, ask(["sysctl", "-n", "hw.ncpu"]), kilobytes(ask(["sysctl", "-n", "hw.memsize"])) // 1024
    group = cgroup_path(read(f"{proc}/self/cgroup"))
    disk = ask(["df", "-kP", env.get("GITHUB_WORKSPACE", ".")]).splitlines()
    sizes = disk[1].split() if len(disk) > 1 else []
    vendor = first_line(read(f"{sysroot}/class/dmi/id/sys_vendor"))
    region = env.get("RUNNER_REGION", "")
    if wants_region(env, vendor):
        region = ask(["curl", "-s", "--max-time", "1", "-H", "Metadata:true", AZURE_REGION])[:40]
    return Facts(cpu_model, cores, flags_digest(field(cpuinfo, "flags")), mem_kb,
                 first_line(read(f"{proc}/sys/kernel/osrelease")) or ask(["uname", "-r"]), ask(["uname", "-m"]),
                 limit(read, sysroot, group, "cpu.max"), limit(read, sysroot, group, "memory.max"),
                 kilobytes(sizes[1]) if len(sizes) > 3 else 0, kilobytes(sizes[3]) if len(sizes) > 3 else 0,
                 ask(["systemd-detect-virt"]), first_line(read(f"{sysroot}/class/dmi/id/product_name")), vendor, region)


class Machine:
    """What the probes touch: files by path (missing: empty), commands by argv (failed: empty), and the metrics file."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Files) -> None:
        self.runner, self.env, self.files = runner, env, files

    def read(self, path: str) -> str:
        return self.files.read_text_or(path, "")

    def ask(self, argv: List[str]) -> str:
        done = self.runner.capture(tool_process.Command(argv, self.env))
        return done.stdout.strip() if done.code == 0 else ""

    def record(self, path: str, line: str) -> None:
        self.files.append_text(path, line + "\n")


def metrics_path(env: Mapping[str, str]) -> str:
    return env.get("CI_METRICS_FILE") or os.path.join(env.get("RUNNER_TEMP") or "/tmp", "ci-metrics/metrics.jsonl")


def main(env: Mapping[str, str], world: Machine) -> int:
    try:
        line = machine_json(gather(env, world.read, world.ask), env)
        print(f"machine: {line}")
        world.record(metrics_path(env), line)
    except (OSError, ValueError):
        print(f"machine: {PROBE_FAILED}")
    return 0


if __name__ == "__main__":
    environment = machine.environment()
    sys.exit(main(environment, Machine(tool_git.shared_runner(), environment, tool_files.Files.here())))
