"""THE MACHINE: the processes, clock and environment the laptop tools touch, in one adapter (the design rules table's
`adapter` row; CLAUDE.md, "Design rules": every other module receives them). scripts/sbt-warm's modules, the JVM gate
(jvm_gate.py, jvm_memory.py, cpu_meter.py) and the stall watchdog (stall_watch.py) read the process table and start,
signal and wait for processes only through it; their tests hand in fakes where they need to.

  environment()                    the process's own environment (a tool's main() hands it on)
  monotonic() / wall() / sleep(s)  the clock
  output(argv) / status(argv)      a command's stdout (and status) / its status, stdout and stderr as asked
  captured(argv)                   a command's status and stdout, its stderr this process's
  errors(argv)                     a command's status and its stderr
  both(argv)                       a command's status, stdout and stderr
  spawn(argv)                      a command started in the background (a Popen)
  send(pid, signal) / alive(pid)   a signal to a process (or its group) / whether it exists
  forward_signals(pid, signums)    the signals this process gets passed on to `pid`
  home() / working_directory()     the user's home / this process's current directory
  own_pid() / waited(proc, s)      this process's pid / whether a spawned command ended within s seconds
  signals_into(signums)            a queue the signals this process gets are put on (a main loop reads them)
  group_alive(pgid) / group_of(pid) / environments()   whether a process group has a member / a process's group / every readable process's environment (/proc)
  replace(argv)                    this process becomes the command (exec)
  spawn_group(argv, env, tty[, mask]) a command leading a process group of its own, handed the terminal (tool_bounded)
  piped(producer, consumer, how)   one command's stdout the next one's stdin (`a | b`): the consumer's status
  listing()                        every process as (pid, program, working directory): /proc on Linux, ps and lsof elsewhere
  ps(...), tree_pids, cpu_centis, any_runnable, any_gone, children_flag   the process table, through `ps` on the PATH
  tree_shrank, kept_pids, pid_list, centis                                pure readings of its listings"""
from __future__ import annotations

import errno
import os
import queue
import signal
import subprocess
import tempfile
import time
from dataclasses import dataclass
from typing import IO, Any, Callable, Dict, List, Mapping, MutableMapping, NoReturn, Optional, Sequence, Set, Tuple, Union

Sink = Union[int, IO[str], IO[bytes], None]
QUIET: Sink = subprocess.DEVNULL  # a Sink dropping what is written to it
PIPE: Sink = subprocess.PIPE     # a Sink run() hands back as the command's output
STDOUT: Sink = subprocess.STDOUT  # an stderr Sink: into the command's stdout's
Process = subprocess.Popen         # what spawn() starts: `machine.Process[bytes]`


def environment() -> MutableMapping[str, str]:
    return os.environ


def monotonic() -> float:
    return time.monotonic()


def wall() -> float:
    return time.time()


def sleep(seconds: float) -> None:
    time.sleep(seconds)


def local_text(form: str, epoch: float) -> str:
    return time.strftime(form, time.localtime(epoch))


# A START REFUSED FOR WANT OF A RESOURCE IS TRIED AGAIN: fork's EAGAIN (the user's process limit), ENFILE / EMFILE (the
# system's or the process's file table full: no pipe), ENOMEM. The command never started, so starting it again runs it
# once. 2026-11-27: under a load of ~67, the night the reconciler logged ENFILE, agentctl twice read a NONZERO EXIT from
# the pre-push hook's `--plan` within seconds -- one `git rev-parse` that could not be started was the plan's exit 1,
# said nowhere. Five tries over ~3 s; still refused: 127, as before.
TRANSIENT_START = frozenset({errno.EAGAIN, errno.ENFILE, errno.EMFILE, errno.ENOMEM})
START_TRIES = 5
START_PAUSE = 0.2  # seconds, doubled each try


def completed(start: Callable[[], "subprocess.CompletedProcess[str]"], raises: bool = False
              ) -> Optional["subprocess.CompletedProcess[str]"]:
    """`start()`'s result, tried again while it is refused for want of a resource; None when it cannot be run (the
    OSError itself with `raises`)."""
    for attempt in range(START_TRIES):
        try:
            return start()
        except OSError as e:
            if not retry_start(e, attempt):
                return refused(e, raises)
            time.sleep(START_PAUSE * 2 ** attempt)
    return None


def retry_start(error: OSError, attempt: int) -> bool:
    """Whether a start refused for want of a resource is tried again after `attempt` (0-based) tries."""
    return error.errno in TRANSIENT_START and attempt + 1 < START_TRIES


def refused(error: OSError, raises: bool) -> None:
    """A start that cannot be retried: None, or the error itself when the caller asked for it."""
    if raises:
        raise error
    return None


def run_child(argv: Sequence[str], timeout: Optional[float] = None, input: Optional[str] = None,
              **popen: Any) -> "subprocess.CompletedProcess[str]":
    """subprocess.run, except that an exception out of the wait (a signal handler's SystemExit) kills the child and
    propagates WITHOUT waiting for it. A handler raising between Popen's `_waitpid_lock.acquire` and its `try` leaves
    the lock held, and run's cleanup `wait()` then blocks on it for ever: 2026-11-29, identity_slice_cli_modes_test left
    its download's lock held and the directory behind, the tool's TERM landing in that window."""
    if input is not None:
        popen["stdin"] = subprocess.PIPE
    process = subprocess.Popen(list(argv), text=True, **popen)
    try:
        out, err = process.communicate(input, timeout=timeout)
    except subprocess.TimeoutExpired:
        process.kill()
        process.communicate()
        raise
    except BaseException:
        process.kill()
        raise
    return subprocess.CompletedProcess(process.args, process.returncode, out, err)


def output(argv: Sequence[str], text_in: Optional[str] = None, cwd: Optional[str] = None,
           env: Optional[MutableMapping[str, str]] = None) -> Tuple[int, str]:
    """(status, stdout) of a command, its stderr dropped; 127 and nothing when it cannot be run."""
    return run(argv, Ran(cwd, env, subprocess.PIPE, subprocess.DEVNULL), text_in)


def captured(argv: Sequence[str], text_in: Optional[str] = None, cwd: Optional[str] = None,
             env: Optional[MutableMapping[str, str]] = None, timeout: Optional[float] = None,
             quiet: bool = False) -> Tuple[int, str]:
    """(status, stdout) of a command, its stderr this process's (a shell's `$(command)`; dropped when `quiet`); 124 past
    `timeout`, 127 and nothing when it cannot be run."""
    return run(argv, Ran(cwd, env, subprocess.PIPE, subprocess.DEVNULL if quiet else None, (), timeout), text_in)


def errors(argv: Sequence[str], cwd: Optional[str] = None, env: Optional[MutableMapping[str, str]] = None,
           out: Sink = subprocess.DEVNULL) -> Tuple[int, str]:
    """(status, stderr) of a command, its stdout dropped (or where `out` says: None, this process's); 127 and nothing
    when it cannot be run."""
    done = completed(lambda: run_child(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=out,
                                       stderr=subprocess.PIPE))
    return (127, "") if done is None else (done.returncode, done.stderr)


def both(argv: Sequence[str], cwd: Optional[str] = None,
         env: Optional[MutableMapping[str, str]] = None) -> Tuple[int, str, str]:
    """(status, stdout, stderr) of a command, its stdin closed; 127 and nothing when it cannot be run."""
    done = completed(lambda: run_child(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                                       stdout=subprocess.PIPE, stderr=subprocess.PIPE))
    return (127, "", "") if done is None else (done.returncode, done.stdout, done.stderr)


def status(argv: Sequence[str], cwd: Optional[str] = None, env: Optional[MutableMapping[str, str]] = None,
           out: Sink = None, err: Sink = None, pass_fds: Sequence[int] = (), timeout: Optional[float] = None) -> int:
    """A command's status, its stdin closed, stdout and stderr where asked (this process's own by default); 124 past
    `timeout`, 127 when it cannot be run."""
    return run(argv, Ran(cwd, env, out, err, tuple(pass_fds), timeout))[0]


@dataclass(frozen=True)
class Ran:
    """How a command runs: where, with what environment, its stdout and stderr, the descriptors it keeps, its bound."""
    cwd: Optional[str] = None
    env: Optional[MutableMapping[str, str]] = None
    out: Sink = None
    err: Sink = None
    pass_fds: Tuple[int, ...] = ()
    timeout: Optional[float] = None
    raises: bool = False   # a command that cannot be started (no such binary) raises its OSError, not status 127


def appended_to(argv: Sequence[str], log: str, timeout: Optional[float] = None, cwd: Optional[str] = None,
                env: Optional[MutableMapping[str, str]] = None) -> int:
    """A command's status, its stdout and stderr appended to the file `log`; 124 past `timeout`, 127 when it cannot be run."""
    with open(log, "ab") as sink:
        return status(argv, cwd=cwd, env=env, out=sink, err=subprocess.STDOUT, timeout=timeout)


def is_file(path: str) -> bool:
    return os.path.isfile(path)


def is_executable(path: str) -> bool:
    return os.access(path, os.X_OK) and os.path.isfile(path)


def run(argv: Sequence[str], how: Ran, text_in: Optional[str] = None) -> Tuple[int, str]:
    """(status, stdout when piped) of a command: 124 past its bound, 127 when it cannot be run (`how.raises`: its OSError)."""
    try:
        done = completed(lambda: run_child(
            argv, input=text_in, cwd=how.cwd, env=how.env, stdout=how.out, stderr=how.err,
            stdin=None if text_in is not None else subprocess.DEVNULL, pass_fds=how.pass_fds, timeout=how.timeout), how.raises)
    except subprocess.TimeoutExpired:
        return 124, ""
    return (127, "") if done is None else (done.returncode, done.stdout or "")


def spawn(argv: Sequence[str], how: Ran = Ran(), own_group: bool = False,
          stdin: Sink = subprocess.DEVNULL) -> "subprocess.Popen[bytes]":
    """A command started in the background, its stdin closed (or `stdin`: None, this process's); in a process group of its
    own with `own_group`."""
    return subprocess.Popen(list(argv), cwd=how.cwd, env=how.env, stdin=stdin, stdout=how.out,
                            stderr=how.err, pass_fds=how.pass_fds, preexec_fn=os.setpgrp if own_group else None)


def spawn_detached(argv: Sequence[str], directory: str, log: str, keep: Sequence[int]) -> int:
    """The pid of `argv` started in `directory` in a process group of its own, under nohup, stdin closed, its stdout and
    stderr appended to `log`, with the descriptors `keep` open."""
    with open(log, "a") as out:
        return spawn(["nohup", *argv], Ran(directory, None, out, subprocess.STDOUT, tuple(keep)), own_group=True).pid


def spawn_group(argv: Sequence[str], env: MutableMapping[str, str], tty: Optional[int],
                mask: Optional[Set[int]] = None) -> "subprocess.Popen[bytes]":
    """A command leading a process group of its own, this process's descriptors (a held ticket on 7 among them) and
    stdin passed on; with `tty` (the terminal it reads, whose foreground this process holds), its group handed that
    foreground before it runs, so one touching the terminal (stty, a prompt) is not stopped. With `mask`, the command
    runs with that signal mask (the caller's own, while it holds signals back across the spawn)."""
    def lead() -> None:
        if mask is not None:
            signal.pthread_sigmask(signal.SIG_SETMASK, mask)
        os.setpgrp()
        if tty is not None:
            signal.signal(signal.SIGTTOU, signal.SIG_IGN)
            try:
                os.tcsetpgrp(tty, os.getpid())
            except OSError:
                pass
            signal.signal(signal.SIGTTOU, signal.SIG_DFL)
    return subprocess.Popen(list(argv), env=dict(env), close_fds=False, preexec_fn=lead)


def piped(producer: Sequence[str], consumer: Sequence[str], how: Ran = Ran()) -> int:
    """`producer | consumer`: the consumer's status, its stdout and stderr where `how` says, the producer's stderr
    this process's; 127 when either cannot be run."""
    try:
        left = subprocess.Popen(list(producer), cwd=how.cwd, env=how.env, stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE)
    except OSError:
        return 127
    try:
        right = subprocess.Popen(list(consumer), cwd=how.cwd, env=how.env, stdin=left.stdout, stdout=how.out,
                                 stderr=how.err)
    except OSError:
        left.kill()
        left.wait()
        return 127
    if left.stdout is not None:
        left.stdout.close()
    code = right.wait()
    left.wait()
    return code


def send(pid: int, signum: int, group: bool = False) -> bool:
    """Whether `signum` reached `pid` (its process group with `group`)."""
    try:
        if group:
            os.killpg(pid, signum)
        else:
            os.kill(pid, signum)
    except OSError:
        return False
    return True


def delivery_error(pid: int, signum: int) -> Optional[OSError]:
    """Why `signum` did not reach `pid` (None when it did)."""
    try:
        os.kill(pid, signum)
    except OSError as error:
        return error
    return None


def signals_into(signums: Sequence[int]) -> "queue.SimpleQueue[int]":
    """A queue each of `signums` this process gets is put on, for its main loop to read: nothing runs in the handler but the put."""
    received: "queue.SimpleQueue[int]" = queue.SimpleQueue()
    for signum in signums:
        signal.signal(signum, lambda got, _frame: received.put(got))
    return received


def forward_signals(pid: int, signums: Sequence[int]) -> None:
    """Each of `signums` this process gets is passed on to `pid` (a shell's `trap "kill -TERM $child" TERM INT HUP`)."""
    for signum in signums:
        signal.signal(signum, lambda received, _frame: send(pid, received))


def home() -> str:
    return os.path.expanduser("~")


def working_directory() -> str:
    return os.getcwd()


def temporary_directory() -> str:
    return tempfile.gettempdir()


def own_pid() -> int:
    return os.getpid()


def parent_pid() -> int:
    return os.getppid()


def waited(proc: "subprocess.Popen[bytes]", seconds: Optional[float]) -> bool:
    """Whether `proc` ended within `seconds` (None: however long it takes)."""
    try:
        proc.wait(seconds)
    except subprocess.TimeoutExpired:
        return False
    return True


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def group_of(pid: int) -> Optional[int]:
    """The process group a process is in; None when there is no such process."""
    try:
        return os.getpgid(pid)
    except OSError:
        return None


def group_alive(pgid: int) -> bool:
    """Whether a process group still has a member."""
    try:
        os.killpg(pgid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def environments() -> Dict[int, bytes]:
    """Every readable process's environment block (NUL-separated `NAME=value`s), off /proc: Linux only, nothing elsewhere."""
    if not os.path.exists("/proc/self/environ"):
        return {}
    found: Dict[int, bytes] = {}
    for name in os.listdir("/proc"):
        try:
            with open(f"/proc/{name}/environ", "rb") as block:
                found[int(name)] = block.read()
        except (OSError, ValueError):
            continue  # gone since the listing, another user's, or no pid
    return found


def listing() -> List[Tuple[int, str, str]]:
    """Every process as (pid, its command line's program, its working directory): off /proc on Linux (a job image need
    not carry ps), else ps and lsof (macOS)."""
    if os.path.exists("/proc/self/cwd"):
        return [process_row(name) for name in os.listdir("/proc") if name.isdigit()]
    rows: List[Tuple[int, str, str]] = []
    for line in ps("-A", "-o", "pid=", "-o", "args=").splitlines():
        words = line.split()
        if len(words) >= 2 and words[0].isdigit():
            rows.append((int(words[0]), words[1], lsof_cwd(int(words[0])) if os.path.basename(words[1]) == "java" else ""))
    return rows


def process_row(name: str) -> Tuple[int, str, str]:
    try:
        with open(f"/proc/{name}/cmdline", "rb") as f:
            program = f.read().split(b"\0", 1)[0].decode(errors="replace")
        return int(name), program or "?", os.readlink(f"/proc/{name}/cwd")
    except OSError:
        return int(name), "?", ""


def lsof_cwd(pid: int) -> str:
    _, found = output(["lsof", "-a", "-d", "cwd", "-p", str(pid), "-Fn"])
    return next((line[1:] for line in found.splitlines() if line.startswith("n")), "")


def enter(directory: str) -> None:
    """This process's working directory made `directory`: a tool's main() does it once, so every relative path and every
    command it starts reads from the repository root (the shell tools' `cd "$ROOT"`)."""
    os.chdir(directory)


def replace(argv: Sequence[str], cwd: Optional[str] = None, env: Optional[Mapping[str, str]] = None) -> NoReturn:
    """This process replaced by `argv` (found on the PATH), run from `cwd` when given, with exactly `env` as its
    environment when given (this process's own otherwise). An OSError is the program that could not be run."""
    if cwd is not None:
        enter(cwd)
    if env is None:
        os.execvp(argv[0], list(argv))
    os.execvpe(argv[0], list(argv), dict(env))


def on_path(program: str, path: Optional[str]) -> Optional[str]:
    """Where `program` is found on the search path `path` (a PATH value; None: the default one), None when nowhere."""
    import shutil  # here, not at the top: it costs 11 ms to load, which every tool importing this module (the git hooks, per commit) would pay
    return shutil.which(program, path=path)


def ps(*args: str) -> str:
    """ps's stdout, empty when it says nothing or cannot be run."""
    return output(["ps", *args])[1]


def pid_list(pids: Sequence[int]) -> str:
    return ",".join(str(p) for p in pids)


def tree_pids(root: int) -> List[int]:
    """`root` and every descendant of it, breadth first."""
    kids: Dict[int, List[int]] = {}
    for line in ps("-axo", "pid=,ppid=").splitlines():
        fields = line.split()
        if len(fields) == 2 and fields[0].isdigit() and fields[1].isdigit():
            kids.setdefault(int(fields[1]), []).append(int(fields[0]))
    queue = [root]
    for pid in queue:
        queue.extend(kids.get(pid, []))
    return queue


def centis(clock: str) -> int:
    """ps's `time` -- [[dd-]hh:]mm:ss[.cc] -- in centiseconds."""
    days, _, rest = clock.rpartition("-")
    seconds = 0.0
    for part in rest.split(":"):
        seconds = seconds * 60 + float(part)
    return round((seconds + (int(days) * 86400 if days else 0)) * 100)


def children_flag() -> List[str]:
    """ps's flag that adds the CPU of a process's exited (reaped) children to its own: `-S` (BSD, procps), else none."""
    return ["-S"] if output(["ps", "-S", "-o", "time=", "-p", str(os.getpid())])[0] == 0 else []


def cpu_centis(pids: Sequence[int], flag: Sequence[str]) -> int:
    """The CPU the live `pids` have used, summed, with their exited children's where ps can add it."""
    if not pids:
        return 0
    return sum(centis(line.strip()) for line in ps(*flag, "-o", "time=", "-p", pid_list(pids)).splitlines()
               if line.strip())


def cpu_each(pids: Sequence[int], flag: Sequence[str]) -> Dict[int, int]:
    """The CPU each live pid of `pids` has used, in centiseconds, with its exited children's where ps can add it."""
    if not pids:
        return {}
    rows = [line.split() for line in ps(*flag, "-o", "pid=,time=", "-p", pid_list(pids)).splitlines()]
    return {int(row[0]): centis(row[1]) for row in rows if len(row) == 2}


def cpu_moved(last: Dict[int, int], now: Dict[int, int], need: int) -> bool:
    """Whether the processes there at both polls used `need` centiseconds between them. Per process, never the sum of
    the live ones: a worker that ended took its CPU out of that sum, and a step made of short workers replacing one
    another (the coupling ratchet's mutants, each ~30 s of mostly waiting on git) read as no CPU for minutes."""
    return sum(max(0, used - last[pid]) for pid, used in now.items() if pid in last) >= need


def any_runnable(pids: Sequence[int]) -> bool:
    """Whether one of the live `pids` is runnable (ps state R): running, or ready and waiting for a CPU."""
    return bool(pids) and any(line.startswith("R") for line in ps("-o", "stat=", "-p", pid_list(pids)).splitlines())


def any_gone(pids: Sequence[int]) -> bool:
    """Whether one of `pids` has ended (gone, or a zombie not yet waited for)."""
    if not pids:
        return False
    states = [line for line in ps("-o", "stat=", "-p", pid_list(pids)).splitlines() if not line.startswith("Z")]
    return len(states) < len(pids)


def tree_shrank(before: Sequence[int], after: Sequence[int]) -> bool:
    """Whether the tree SHRANK between two polls: a pid of `before` is not in `after`, and every pid of `after` was in
    `before` (sbt-warm's client watch counts it as progress: a wind-down; a tree only replacing its processes is none)."""
    return set(after) <= set(before) and bool(set(before) - set(after))


def kept_pids(before: Sequence[int], after: Sequence[int]) -> List[int]:
    """The pids of `after` that were in `before` too."""
    earlier = set(before)
    return [p for p in after if p in earlier]
