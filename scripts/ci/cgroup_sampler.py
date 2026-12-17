#!/usr/bin/env python3
"""The job's own memory and disk writes, read from its cgroup (the job container's, which holds the job's dockerd and
the mongod container inside it) -- and, beside them, the machine's resources as a time series, for the job's ci-metrics
artifact (scripts/ci/job_metrics.py, .github/actions/job-telemetry, scripts/ci/ci_trends.py).

  cgroup-sampler.sh start [seconds]   # in the background: the maxima of anon, shmem (tmpfs), anon+shmem, and the
                                      # java and mongod RSS, every <seconds> (default 5), into $CGROUP_SAMPLER_OUT;
                                      # and every <seconds> one row of $CGROUP_SAMPLER_OUT.series (the machine: CPU
                                      # ticks incl. steal, load, run queue, memory, swap, PSI totals, disk sectors and
                                      # free space, network bytes, open files, OOM kills), rows of .procs (per command:
                                      # processes, RSS, CPU ticks, threads, for every command over 20 MB) and each new
                                      # JVM's command line in .jvms
  cgroup-sampler.sh report            # memory.peak against memory.max, the maxima, memory.events, io.stat, GC logs

OVERHEAD: one sample reads /proc/<pid>/stat and the cgroup files and runs one df: a few ms of CPU every 5 s. Nothing it
does can fail the job: the loop ignores every error.

memory.peak alone is not the answer: it counts page cache, which the kernel reclaims before it OOM-kills. What cannot be
reclaimed is anon (the JVM's heap, mongod's cache) plus shmem (a tmpfs data directory) -- that sum is what has to stay
under memory.max.

Disk writes: io.stat's `9:3` line is the RAID1 md device itself; its two members are counted again on their own lines,
so summing every line triples a write.

CGROUP_ROOT stands in for /sys/fs/cgroup and PROC_ROOT for /proc, for a test. Stdlib only. job_metrics.py and the
convergence leg run it by the name scripts/ci/cgroup-sampler.sh; tested by cgroup_sampler_test.py beside it."""
from __future__ import annotations

import functools
import glob
import os
import re
import sys
from typing import Callable, Dict, List, Mapping, Optional, Protocol, Sequence, Set, Tuple
import ci_machine  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
# The machine's figures, one tab-separated row, cumulative counters as the kernel keeps them.
SERIES_HEADER = ("t", "cpu_total", "cpu_busy", "cpu_user", "cpu_sys", "cpu_iowait", "cpu_steal", "load1",
                 "procs_running", "mem_total_kb", "mem_avail_kb", "swap_total_kb", "swap_free_kb", "psi_cpu_some_us",
                 "psi_mem_some_us", "psi_mem_full_us", "psi_io_some_us", "psi_io_full_us", "disk_read_sectors",
                 "disk_write_sectors", "disk_free_kb", "oom_kill", "net_rx_bytes", "net_tx_bytes", "open_files")
PROCS_HEADER = "t\tcomm\tprocs\trss_kb\tticks\tthreads\n"
DISK = re.compile(r"^(sd[a-z]+|vd[a-z]+|xvd[a-z]+|nvme[0-9]+n[0-9]+)$")
GC_HEAP = re.compile(r"[0-9]+M->([0-9]+)M\(([0-9]+)M\)")
Row = Dict[str, str]


def number(text: str) -> int:
    """awk's reading of a field as a number: its leading digits, else 0."""
    found = re.match(r"-?[0-9]+", text.strip())
    return int(found.group(0)) if found else 0


class Host(Protocol):
    """What the sampler asks of the machine: `DiskHost` answers from /proc, the cgroup and `df`, a unit test's from a table."""

    def read(self, path: str) -> Optional[str]: ...

    def glob(self, pattern: str) -> List[str]: ...

    def size_of(self, path: str) -> Optional[int]: ...

    def append(self, path: str, text: str) -> None: ...

    def write(self, path: str, text: str) -> None: ...

    def replace(self, path: str, text: str) -> None: ...

    def df(self, target: str) -> str: ...

    def wall(self) -> float: ...

    def sleep(self, seconds: float) -> None: ...

    def page_size(self) -> int: ...


class DiskHost:
    """The machine's answers (the leaf: each method one effect, no decision beyond "it could not be read")."""

    def read(self, path: str) -> Optional[str]:
        try:
            with open(path, errors="replace") as f:
                return f.read()
        except OSError:
            return None

    def glob(self, pattern: str) -> List[str]:
        return glob.glob(pattern)

    def size_of(self, path: str) -> Optional[int]:
        return os.path.getsize(path) if os.path.isfile(path) else None

    def append(self, path: str, text: str) -> None:
        with open(path, "a") as f:
            f.write(text)

    def write(self, path: str, text: str) -> None:
        with open(path, "w") as f:
            f.write(text)

    def replace(self, path: str, text: str) -> None:
        """`path` whole or not at all: written beside it, then renamed over it."""
        self.write(path + ".tmp", text)
        os.replace(path + ".tmp", path)

    def df(self, target: str) -> str:
        try:
            return ci_machine.run(["df", "-kP", target], stdout=ci_machine.PIPE, stderr=ci_machine.DEVNULL).stdout
        except OSError:
            return ""

    def wall(self) -> float:
        return ci_machine.wall()

    def sleep(self, seconds: float) -> None:
        ci_machine.sleep(seconds)

    def page_size(self) -> int:
        return os.sysconf("SC_PAGESIZE")


def gb(value: str) -> str:
    try:
        bytes_ = float(value)
    except ValueError:
        bytes_ = float(number(value))
    return "%.2f GB" % (bytes_ / 1e9)


def psi_total(line: str) -> str:
    return next((field[len("total="):] for field in line.split() if field.startswith("total=")), "")


def psi_columns(files_fields: List[List[str]], some: str, full: Optional[str]) -> Row:
    """One pressure file's columns: its `some` line's total, and its other line's (the `full` one) where there is a column."""
    columns: Row = {}
    for fields in files_fields:
        if fields[:1] == ["some"]:
            columns[some] = psi_total(" ".join(fields))
        elif fields and full:
            columns[full] = psi_total(" ".join(fields))
    return columns


def net_totals(device_fields: List[List[str]]) -> Row:
    """Every link's received and sent bytes summed over /proc/net/dev's rows, loopback's aside; none without a link."""
    links = [f for f in device_fields if f and f[0].endswith(":") and f[0] != "lo:" and len(f) >= 10]
    return {"net_rx_bytes": str(sum(number(f[1]) for f in links)),
            "net_tx_bytes": str(sum(number(f[9]) for f in links))} if links else {}


def df_target(env: Mapping[str, str]) -> str:
    """What `df` measures: the job's workspace, else the root."""
    return env.get("GITHUB_WORKSPACE") or "/"


def df_free_column(output: str) -> str:
    """The available-KB column of `df -kP`'s one data line, "" when there is none."""
    lines = output.split("\n")
    return lines[1].split()[3] if len(lines) > 1 and len(lines[1].split()) > 3 else ""


def series_text(row: Row) -> str:
    """One series row, its columns in the header's order, a missing one empty."""
    return "\t".join(row.get(name, "") for name in SERIES_HEADER) + "\n"


class Machine:
    """The /proc files of one series row, each read into the row's columns."""

    def __init__(self, proc: str, env: Mapping[str, str], host: Host) -> None:
        self.proc = proc
        self.env = env
        self.host = host

    def lines(self, name: str) -> List[List[str]]:
        text = self.host.read(os.path.join(self.proc, name))
        return [line.split() for line in text.split("\n")] if text is not None else []

    def cpu(self, row: Row) -> None:
        for fields in self.lines("stat"):
            if fields[:1] == ["cpu"]:
                f = [number(x) for x in fields[1:]] + [0] * 10
                user, sys_, idle, iowait, steal = f[0] + f[1], f[2] + f[5] + f[6], f[3], f[4], f[7]
                row.update(cpu_total=str(user + sys_ + idle + iowait + steal), cpu_busy=str(user + sys_ + steal),
                           cpu_user=str(user), cpu_sys=str(sys_), cpu_iowait=str(iowait), cpu_steal=str(steal))

    def load(self, row: Row) -> None:
        for fields in self.lines("loadavg"):
            if len(fields) >= 4:
                row.update(load1=fields[0], procs_running=fields[3].split("/")[0])

    def memory(self, row: Row) -> None:
        values = {fields[0]: fields[1] for fields in self.lines("meminfo") if len(fields) >= 2}
        row.update(mem_total_kb=values.get("MemTotal:", ""), mem_avail_kb=values.get("MemAvailable:", ""),
                   swap_total_kb=values.get("SwapTotal:", ""), swap_free_kb=values.get("SwapFree:", ""))

    def pressure(self, row: Row) -> None:
        for kind, some, full in (("cpu", "psi_cpu_some_us", None), ("memory", "psi_mem_some_us", "psi_mem_full_us"),
                                 ("io", "psi_io_some_us", "psi_io_full_us")):
            row.update(psi_columns(self.lines(f"pressure/{kind}"), some, full))

    def disks(self, row: Row) -> None:
        sectors: List[Tuple[int, int]] = [(number(f[5]), number(f[9])) for f in self.lines("diskstats")
                                          if len(f) >= 10 and DISK.match(f[2])]
        if sectors:
            row.update(disk_read_sectors=str(sum(r for r, _ in sectors)),
                       disk_write_sectors=str(sum(w for _, w in sectors)))

    def counters(self, row: Row) -> None:
        """OOM kills and open files: the first field after a key, or a file's first field."""
        for name, key, column in (("vmstat", "oom_kill", "oom_kill"), ("sys/fs/file-nr", None, "open_files")):
            for fields in self.lines(name):
                if key is None and fields:
                    row[column] = fields[0]
                elif fields[:1] == [key] and len(fields) >= 2:
                    row[column] = fields[1]

    def network(self, row: Row) -> None:
        """Every link's bytes but loopback's."""
        row.update(net_totals(self.lines("net/dev")))

    def free_kb(self) -> str:
        return df_free_column(self.host.df(df_target(self.env)))

    def series_line(self) -> str:
        row: Row = {"t": str(int(self.host.wall())), "disk_free_kb": self.free_kb()}
        for read_into in (self.cpu, self.load, self.memory, self.pressure, self.disks, self.counters,
                          self.network):
            read_into(row)
        return series_text(row)


class Command:
    """One command's processes, summed."""

    def __init__(self) -> None:
        self.count = 0
        self.ticks = 0
        self.threads = 0
        self.rss_kb = 0.0


def fold_processes(stats: Sequence[str], page: int) -> Tuple[Dict[str, Command], List[str]]:
    """Per command, over the first line of every process's /proc/<pid>/stat: the processes, their RSS, their CPU
    ticks so far and their threads; and the pids of the JVMs, whose command lines the loop keeps."""
    commands: Dict[str, Command] = {}
    jvms: List[str] = []
    for text in stats:
        opened, closed = text.find("("), text.rfind(")")
        if opened < 0 or closed < 0:
            continue
        comm = re.sub(r"[ \t]", "_", text[opened + 1:closed])
        # after comm: state(1) ... utime(12) stime(13) ... num_threads(18) ... rss pages(22)
        f = text[closed + 2:].split() + ["0"] * 22
        command = commands.setdefault(comm, Command())
        command.count += 1
        command.ticks += number(f[11]) + number(f[12])
        command.threads += number(f[17])
        command.rss_kb += number(f[21]) * page / 1024
        if comm == "java":
            jvms.append(text[:max(opened - 1, 0)])
    return commands, jvms


def first_line(text: Optional[str]) -> str:
    """A /proc/<pid>/stat file's one line; "" for a process that was gone when it was read."""
    return (text or "").split("\n")[0]


def process_rows(proc: str, page: int, host: Host) -> Tuple[Dict[str, Command], List[str]]:
    paths = host.glob(os.path.join(glob.escape(proc), "[0-9]*", "stat"))
    return fold_processes([first_line(host.read(path)) for path in paths], page)


def kept_commands(commands: Mapping[str, Command]) -> Dict[str, Command]:
    """The commands worth a row: over 20 MB, or the two the job is about."""
    return {c: m for c, m in commands.items() if m.rss_kb >= 20480 or c in ("java", "mongod")}


def procs_text(now: str, kept: Mapping[str, Command]) -> str:
    return "".join(f"{now}\t{c}\t{m.count}\t{int(m.rss_kb)}\t{m.ticks}\t{m.threads}\n" for c, m in kept.items())


def maxima_after(maxima: Mapping[str, int], anon: int, shmem: int, kept: Mapping[str, Command]) -> Dict[str, int]:
    """The running maxima after one more sample: the cgroup's anon and shmem, their sum and the java and mongod RSS."""
    rss = {name: int(kept[name].rss_kb) * 1024 if name in kept else 0 for name in ("java", "mongod")}
    now_values = {"anon": anon, "shmem": shmem, "anon+shmem": anon + shmem, "java-rss": rss["java"],
                  "mongod-rss": rss["mongod"]}
    return {key: max(maxima[key], value) for key, value in now_values.items()}


def page_size(configured: str, system: int) -> int:
    """The memory page size: the test's override when it is a positive number, else the system's."""
    return number(configured) or system


def needs_header(size: Optional[int]) -> bool:
    """A series or procs file needs its header line when it is missing or empty."""
    return not size


def attempt(action: Callable[[], None]) -> None:
    """Nothing the sampler does can fail the job: an unreadable file or a bad number skips the step."""
    try:
        action()
    except (OSError, ValueError):
        pass


class Sampler:
    def __init__(self, env: Mapping[str, str], host: Host) -> None:
        self.env = env
        self.host = host
        self.cg = env.get("CGROUP_ROOT") or "/sys/fs/cgroup"
        self.proc = env.get("PROC_ROOT") or "/proc"
        self.out = env.get("CGROUP_SAMPLER_OUT") or os.path.join(env.get("RUNNER_TEMP") or "/tmp",
                                                                 "cgroup-sampler.max")
        self.maxima = {"anon": 0, "shmem": 0, "anon+shmem": 0, "java-rss": 0, "mongod-rss": 0}
        self.seen: Set[str] = set()

    def stat_of(self, key: str) -> str:
        for line in (self.host.read(os.path.join(self.cg, "memory.stat")) or "").split("\n"):
            fields = line.split()
            if fields[:1] == [key] and len(fields) >= 2:
                return fields[1]
        return ""

    def append(self, suffix: str, text: str) -> None:
        self.host.append(self.out + suffix, text)

    def headers(self) -> None:
        for suffix, header in ((".series", "\t".join(SERIES_HEADER) + "\n"), (".procs", PROCS_HEADER)):
            self.write_missing_header(self.out + suffix, header)

    def write_missing_header(self, path: str, header: str) -> None:
        if needs_header(self.host.size_of(path)):
            self.host.write(path, header)

    def sample(self, page: int) -> None:
        self.append(".series", Machine(self.proc, self.env, self.host).series_line())
        commands, jvms = process_rows(self.proc, page, self.host)
        now = str(int(self.host.wall()))
        kept = kept_commands(commands)
        self.append(".procs", procs_text(now, kept))
        self.keep_jvms(jvms)
        self.keep_maxima(kept)

    def keep_jvms(self, jvms: List[str]) -> None:
        """Each new JVM's command line, once."""
        for pid in jvms:
            if pid not in self.seen:
                self.seen.add(pid)
                cmdline = (self.host.read(os.path.join(self.proc, pid, "cmdline")) or "").replace("\0", " ")[:4000]
                self.append(".jvms", f"{pid}\t{cmdline}\n")

    def keep_maxima(self, kept: Dict[str, Command]) -> None:
        self.maxima = maxima_after(self.maxima, number(self.stat_of("anon")), number(self.stat_of("shmem")), kept)
        self.host.replace(self.out, "".join(f"{key} {value}\n" for key, value in self.maxima.items()))

    def loop(self, every: float) -> None:
        page = page_size(self.env.get("SAMPLER_PAGE_SIZE", ""), self.host.page_size())
        attempt(self.headers)
        while True:
            attempt(functools.partial(self.sample, page))
            self.host.sleep(every)

    def report(self) -> None:
        self.report_memory()
        self.report_io()
        for log in gc_logs(self.env, self.host):
            print(gc_summary(log, self.host))

    def report_memory(self) -> None:
        stat = dict(anon=self.stat_of("anon"), shmem=self.stat_of("shmem"), file=self.stat_of("file"))
        for line in memory_lines(self.host.read(os.path.join(self.cg, "memory.max")), self.host.read(os.path.join(self.cg, "memory.peak")),
                                 self.host.read(self.out), self.host.read(os.path.join(self.cg, "memory.events")), stat):
            print(line)

    def report_io(self) -> None:
        for line in io_lines(self.host.read(os.path.join(self.cg, "io.stat"))):
            print(line)


def memory_lines(limit_text: Optional[str], peak_text: Optional[str], maxima_text: Optional[str],
                 events_text: Optional[str], stat: Mapping[str, str]) -> List[str]:
    """The report's memory lines over the cgroup's files as read (None: unreadable): the limit, the peak, each kept
    maximum, the events and the current anon, shmem and file."""
    limit, peak = (limit_text or "").strip(), (peak_text or "").strip()
    lines = [f"[cgroup] memory.max {limit} ({'unlimited' if limit == 'max' else gb(limit)})",
             f"[cgroup] memory.peak {peak or '?'} ({gb(peak or '0')}) -- page cache included"]
    for line in (maxima_text or "").splitlines():
        key, _, value = line.strip().partition(" ")
        lines.append(f"[cgroup] max {key} {value.strip()} ({gb(value.strip())})")
    events = (events_text or "").replace("\n", " ")
    lines.append(f"[cgroup] memory.events: {events}")
    lines.append(f"[cgroup] now: anon {gb(stat['anon'])}, shmem {gb(stat['shmem'])}, file {gb(stat['file'])}")
    return lines


def io_lines(text: Optional[str]) -> List[str]:
    """One line per device of io.stat: its written bytes."""
    lines: List[str] = []
    for line in (text or "").splitlines():
        device, *rest = line.split() or [""]
        written = next((field[len("wbytes="):] for field in rest if field.startswith("wbytes=")), "") or "0"
        lines.append(f"[cgroup] io.stat {device} wbytes {written} ({gb(written)})")
    return lines


def gc_logs(env: Mapping[str, str], host: Host) -> List[str]:
    return sorted(host.glob("/tmp/gc-*.log")) + sorted(host.glob(os.path.join(
        glob.escape(env.get("RUNNER_TEMP") or "/tmp"), "ci-gc", "gc-*.log")))


def gc_summary(log: str, host: Host) -> str:
    """"... Pause Young (Normal) (G1 Evacuation Pause) 8000M->3000M(10240M) 12.3ms": the after-GC heap is the live
    set's bound."""
    collections = full = after = committed = 0
    for line in (host.read(log) or "").splitlines():
        heap = GC_HEAP.search(line)
        if heap:
            after, committed = max(after, int(heap.group(1))), max(committed, int(heap.group(2)))
            collections += 1
            full += "Pause Full" in line
    return (f"[gc] {log}: {collections} collections, max after-GC heap {after} MB, max committed {committed} MB, "
            f"{full} full")


def detach_stdio() -> None:
    os.setsid()
    null = os.open(os.devnull, os.O_RDWR)
    for fd in (0, 1, 2):
        os.dup2(null, fd)


def start(sampler: Sampler, every: float) -> int:
    """The loop in a detached child, its output nowhere: the step that started it goes on at once."""
    if os.fork() > 0:
        return 0
    detach_stdio()
    try:
        sampler.loop(every)
    finally:
        os._exit(0)


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    sampler = Sampler(env, DiskHost())
    if argv[:1] == ["start"]:
        return start(sampler, float(argv[1]) if len(argv) > 1 and argv[1] else 5.0)
    if argv[:1] == ["report"]:
        sampler.report()
        return 0
    print(f"usage: {os.path.join(HERE, 'cgroup-sampler.sh')} start [seconds] | report", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(ci_machine.environment())))
