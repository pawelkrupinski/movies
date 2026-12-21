"""THE MACHINE, for the scripts/ci tools that run in a sparse checkout (scripts/ci alone, no scripts/lib, so no
`machine`, `tool_git` or `tool_process`): the one place they reach the environment, the clock and a process, so
every other tool receives them from its `main()` and this module is the single adapter row for scripts/ci
(test/resources/design-rules.tsv). The same shape as scripts/lib/processes/machine.py, kept apart because that directory is
not there."""
from __future__ import annotations

import contextlib
import datetime
import glob as globbing
import os
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import urllib.parse
import urllib.request
from typing import IO, Any, Callable, Generator, List, Mapping, MutableMapping, NoReturn, Optional, Protocol, Sequence, Tuple, Union



class Machine(Protocol):
    """The part of this module a tool's commands take as a parameter (`main()` passes the module itself), so a command is
    a function of the environment and the files it is handed and a unit test hands it a dict-backed one."""

    def environment(self) -> Mapping[str, str]: ...

    def read_text(self, path: str, encoding: Optional[str] = None, errors: Optional[str] = None) -> str: ...

    def write_text(self, path: str, text: str, encoding: Optional[str] = None) -> None: ...

    def append_text(self, path: str, text: str, encoding: Optional[str] = None) -> None: ...

    def wall(self) -> float: ...

    def run(self, argv: Sequence[str], capture_output: bool = False, check: bool = False,
            timeout: Optional[float] = None) -> "subprocess.CompletedProcess[str]": ...


PIPE = subprocess.PIPE
DEVNULL = subprocess.DEVNULL
STDOUT = subprocess.STDOUT


def environment() -> MutableMapping[str, str]:
    return os.environ


def wall() -> float:
    return time.time()


def monotonic() -> float:
    return time.monotonic()


def load1() -> float:
    """The one-minute load average."""
    return os.getloadavg()[0]


def today() -> datetime.date:
    return datetime.date.today()


def run(argv: Sequence[str], capture_output: bool = False, check: bool = False,
        timeout: Optional[float] = None, stdout: Union[int, IO[str], None] = None,
        input_text: Optional[str] = None, cwd: Optional[str] = None,
        extra_env: Optional[Mapping[str, str]] = None, stderr: Optional[int] = None,
        env: Optional[Mapping[str, str]] = None, stdin: Optional[int] = None) -> "subprocess.CompletedProcess[str]":
    """subprocess.run with the keywords the tools use; the output is text. `env` is the child's whole environment,
    `extra_env` what is added to this process's own."""
    return subprocess.run(list(argv), capture_output=capture_output, text=True, check=check, timeout=timeout,
                          stdout=stdout, stderr=stderr, stdin=stdin, input=input_text, cwd=cwd,
                          env=dict(env) if env is not None else {**os.environ, **extra_env} if extra_env else None)


def run_bounded(argv: Sequence[str], timeout: float, sink: IO[str]) -> Optional[int]:
    """The exit status (output and errors into `sink`), or None: still running at `timeout` seconds, so killed."""
    try:
        return subprocess.run(list(argv), text=True, timeout=timeout, stdout=sink, stderr=subprocess.STDOUT).returncode
    except subprocess.TimeoutExpired:
        return None


def replace_process(argv: Sequence[str], env: Mapping[str, str]) -> NoReturn:
    """Replaces this process by a command found on the PATH, with exactly `env` as its environment; returns only by
    raising OSError when it cannot start."""
    os.execvpe(argv[0], list(argv), dict(env))


def run_while(argv: Sequence[str], env: Mapping[str, str], every: float, keep_going: Callable[[float], bool],
              stdout: Union[int, IO[str], None] = None) -> Optional[int]:
    """Runs a command with exactly `env`, its stdin closed, asking `keep_going(seconds waited)` each `every` seconds it
    is still running: its exit status, or None once told to stop, when it has been killed and reaped."""
    with subprocess.Popen(list(argv), env=dict(env), stdin=subprocess.DEVNULL, stdout=stdout, text=True) as process:
        waited = 0.0
        while True:
            try:
                return process.wait(timeout=every)
            except subprocess.TimeoutExpired:
                waited += every
                if not keep_going(waited):
                    process.kill()
                    process.wait()
                    return None


def capture_bytes(argv: Sequence[str], timeout: Optional[float] = None,
                  env: Optional[Mapping[str, str]] = None) -> "subprocess.CompletedProcess[bytes]":
    """A command run to completion with its output captured as bytes, raising CalledProcessError on a failure; `env` is
    the child's whole environment (this process's own when None)."""
    return subprocess.run(list(argv), check=True, capture_output=True, timeout=timeout,
                          env=dict(env) if env is not None else None)


def stream_lines(argv: Sequence[str], on_line: Callable[[str], None]) -> int:
    """Runs a command with its stderr folded into its stdout, handing each line (without its newline) on as it comes;
    its exit status."""
    with subprocess.Popen(list(argv), stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True) as process:
        for line in process.stdout or []:
            on_line(line.rstrip("\n"))
        return process.wait()


def sleep(seconds: float) -> None:
    time.sleep(seconds)


def glob(pattern: str, recursive: bool = False) -> "list[str]":
    """The paths matching a shell pattern (`**` spanning directories when `recursive`), sorted."""
    return sorted(globbing.glob(pattern, recursive=recursive))


def glob_escape(path: str) -> str:
    """`path` with its glob characters made literal, to join into a pattern."""
    return globbing.escape(path)


def which(program: str, path: Optional[str] = None) -> Optional[str]:
    """Where `program` is on `path` (this process's PATH when None), or None."""
    return shutil.which(program, path=path)


def is_executable(path: str) -> bool:
    return os.access(path, os.X_OK)


def is_file(path: str) -> bool:
    return os.path.isfile(path)


def exists(path: str) -> bool:
    return os.path.exists(path)


def is_directory(path: str) -> bool:
    return os.path.isdir(path)


def is_link(path: str) -> bool:
    """A symbolic link (itself, never what it points at); False when there is none."""
    return os.path.islink(path)


def is_writable_directory(path: str) -> bool:
    """A directory (or a link to one) this process may list and make entries in."""
    return os.path.isdir(path) and os.access(path, os.W_OK | os.X_OK)


def is_readable(path: str) -> bool:
    """A path this process may read (False for one that is not there)."""
    return os.access(path, os.R_OK)


def set_mode(path: str, mode: int) -> None:
    """`path`'s permission bits made `mode`."""
    os.chmod(path, mode)


def touch(path: str) -> None:
    """`path`'s modification time made now (OSError when there is none or it cannot be written)."""
    os.utime(path)


def size(path: str) -> int:
    """A file's size in bytes (FileNotFoundError when absent)."""
    return os.path.getsize(path)


def mtime(path: str) -> float:
    """A file's modification time, epoch seconds (FileNotFoundError when absent)."""
    return os.stat(path).st_mtime


def list_directory(directory: str) -> List[str]:
    """The names in a directory, sorted (FileNotFoundError when absent)."""
    return sorted(os.listdir(directory))


def walk_files(top: str) -> List[Tuple[str, List[str]]]:
    """(directory, its file names) of `top` and every directory below it, in os.walk's order; none when `top` is absent."""
    return [(directory, names) for directory, _, names in os.walk(top)]


def make_directories(path: str) -> None:
    """The directory and its parents, none the worse when it is there."""
    os.makedirs(path, exist_ok=True)


def read_text(path: str, encoding: Optional[str] = None, errors: Optional[str] = None, newline: Optional[str] = None) -> str:
    """A text file's whole content, as open(path) reads it (the locale's encoding unless one is named; `newline=""` keeps
    every line ending as written)."""
    with open(path, encoding=encoding, errors=errors, newline=newline) as f:
        return f.read()


def read_text_if_present(path: str) -> str:
    """A text file's whole content, or "" when it is not there or cannot be read (a kernel file another OS lacks)."""
    try:
        return read_text(path)
    except OSError:
        return ""


def read_bytes(path: str) -> bytes:
    """A file's whole content as bytes."""
    with open(path, "rb") as f:
        return f.read()


def lines(path: str, encoding: Optional[str] = None, errors: Optional[str] = None) -> Generator[str]:
    """A text file a line at a time (newlines kept, as iterating open(path) gives them): a large export is never held."""
    with open(path, encoding=encoding, errors=errors) as f:
        yield from f


def write_text(path: str, text: str, encoding: Optional[str] = None) -> None:
    with open(path, "w", encoding=encoding) as f:
        f.write(text)


def write_bytes(path: str, data: bytes) -> None:
    with open(path, "wb") as f:
        f.write(data)


def remove_if_present(path: str) -> None:
    if os.path.exists(path):
        os.remove(path)


def append_text(path: str, text: str, encoding: Optional[str] = None) -> None:
    with open(path, "a", encoding=encoding) as f:
        f.write(text)


def replace(source: str, target: str) -> None:
    """`source` renamed over `target` (atomic on one filesystem)."""
    os.replace(source, target)


def make_directory(path: str) -> None:
    """One directory, its parent there (FileExistsError when it is)."""
    os.mkdir(path)


def make_scratch_directory(prefix: str, parent: Optional[str] = None) -> str:
    """A new empty directory under `parent` (the system's temporary one when None): its path, for the caller to remove."""
    return tempfile.mkdtemp(prefix=prefix, dir=parent)


def remove_tree(path: str) -> None:
    """A directory and all below it; none the worse when it is not there or a part cannot be removed."""
    shutil.rmtree(path, ignore_errors=True)


def copy_file(source: str, target: str) -> None:
    """`source`'s bytes into `target`."""
    shutil.copyfile(source, target)


def copy_tree(source: str, target: str) -> None:
    """A directory whole into `target`, merged where it is there."""
    shutil.copytree(source, target, dirs_exist_ok=True)


def remove(path: str) -> None:
    """A file removed (FileNotFoundError when absent)."""
    os.remove(path)


def times_ns(path: str) -> Tuple[int, int]:
    """(access, modification) time of a path in nanoseconds (OSError when unreadable)."""
    status = os.stat(path)
    return status.st_atime_ns, status.st_mtime_ns


def set_access_time_ns(path: str, access_ns: int) -> None:
    """`path`'s access time set, its modification time kept (OSError when unreadable)."""
    os.utime(path, ns=(access_ns, os.stat(path).st_mtime_ns))


def open_text(path: str, mode: str = "r", encoding: Optional[str] = None, errors: Optional[str] = None) -> IO[str]:
    """A text file opened for the caller to close: a sink handed to a child process, say."""
    return open(path, mode, encoding=encoding, errors=errors)


def create_private_file(path: str) -> int:
    """A file created or emptied for its owner alone (mode 0600): its file descriptor, for the caller to close."""
    return os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)


def change_directory(path: str) -> None:
    """This process's working directory moved."""
    os.chdir(path)


@contextlib.contextmanager
def scratch() -> Generator[str]:
    """A temporary directory, removed with its contents when the block ends."""
    with tempfile.TemporaryDirectory() as directory:
        yield directory


def available_bytes(path: str) -> int:
    """What a user may still write on the filesystem holding `path` (df's Avail)."""
    status = os.statvfs(path)
    return status.f_bavail * status.f_frsize


def spawn_detached(argv: Sequence[str], env: Optional[Mapping[str, str]] = None) -> None:
    """Starts a command in a session of its own (with exactly `env` as its environment when given), its output discarded,
    and does not wait for it."""
    subprocess.Popen(list(argv), env=dict(env) if env is not None else None, stdin=subprocess.DEVNULL,
                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True)


def run_detached(task: Callable[[], None]) -> None:
    """`task` in a detached child (a session of its own, its stdio on /dev/null): returns in the parent at once, the child
    ends with the task."""
    if os.fork() > 0:
        return
    os.setsid()
    null = os.open(os.devnull, os.O_RDWR)
    for fd in (0, 1, 2):
        os.dup2(null, fd)
    try:
        task()
    finally:
        os._exit(0)


def run_pipeline(stages: Sequence[Sequence[str]], stdin_path: Optional[str] = None,
                 stdout_path: Optional[str] = None) -> List[int]:
    """Commands piped each into the next, the first reading the file `stdin_path` and the last writing the file
    `stdout_path` (made empty) when given: every command's exit status, in order. OSError when `stdin_path` cannot be
    opened, before anything runs."""
    with contextlib.ExitStack() as files:
        feed: Optional[IO[bytes]] = files.enter_context(open(stdin_path, "rb")) if stdin_path else None
        sink = files.enter_context(open(stdout_path, "wb")) if stdout_path else None
        processes: List["subprocess.Popen[bytes]"] = []
        for index, argv in enumerate(stages):
            last = index == len(stages) - 1
            process = subprocess.Popen(list(argv), stdin=feed, stdout=sink if last else subprocess.PIPE)
            if processes and feed is not None:
                feed.close()  # the next command holds the read end now
            feed = process.stdout
            processes.append(process)
        return [process.wait() for process in processes]


def background(argv: Sequence[str]) -> Callable[[], None]:
    """Starts a command beside the caller and hands back what ends it (its process, not a group)."""
    process = subprocess.Popen(list(argv))

    def stop() -> None:
        process.terminate()
        process.wait()
    return stop


def start(argv: Sequence[str], extra_env: Optional[Mapping[str, str]] = None) -> "subprocess.Popen[bytes]":
    """Starts a command beside the caller, with the extra environment over its own, and hands back the process."""
    return subprocess.Popen(list(argv), env={**os.environ, **extra_env} if extra_env else None)


def _tee(source: IO[bytes], sink: IO[bytes], log: List[bytes]) -> None:
    while True:
        chunk = os.read(source.fileno(), 65536)
        if not chunk:
            return
        sink.write(chunk)
        sink.flush()
        log.append(chunk)


def run_teed(argv: Sequence[str]) -> "tuple[int, str]":
    """`argv` with its stdout and stderr kept apart (a caller may read either), each copied to ours and into the log: its
    shell-style status (128 + the signal when killed) and the log."""
    proc = start_piped(argv)
    log: List[bytes] = []
    assert proc.stdout is not None and proc.stderr is not None
    readers = [threading.Thread(target=_tee, args=(proc.stdout, sys.stdout.buffer, log)),
               threading.Thread(target=_tee, args=(proc.stderr, sys.stderr.buffer, log))]
    for reader in readers:
        reader.start()
    code = proc.wait()
    for reader in readers:
        reader.join()
    return (code if code >= 0 else 128 - code), b"".join(log).decode("utf-8", "replace")


def head_text(url: str) -> str:
    """The response head `curl --head` prints for `url` ("" when curl cannot run)."""
    try:
        return run(["curl", "-sS", "--head", "--max-time", "10", url], stdin=DEVNULL, stdout=PIPE, stderr=DEVNULL).stdout
    except OSError:
        return ""


def start_piped(argv: Sequence[str]) -> "subprocess.Popen[bytes]":
    """Starts a command beside the caller with its stdout and stderr each a pipe of its own, and hands back the process."""
    return subprocess.Popen(list(argv), stdout=subprocess.PIPE, stderr=subprocess.PIPE)


class TeedProcess:
    """A command with both its streams teed to a log file and to this process's own output: `wait` is the command's
    status (a signal's number as a shell reports it), after the tee has drained."""

    def __init__(self, argv: Sequence[str], log: str) -> None:
        sys.stdout.flush()
        self.command = subprocess.Popen(list(argv), stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.tee = subprocess.Popen(["tee", log], stdin=self.command.stdout)
        self.pid = self.command.pid

    def wait(self) -> int:
        status = self.command.wait()
        self.tee.wait()
        return status if status >= 0 else 128 - status

    def poll(self) -> Optional[int]:
        return self.command.poll()

    def send_signal(self, sig: int) -> None:
        self.command.send_signal(sig)


class NoRedirect(urllib.request.HTTPRedirectHandler):
    """A redirect is not followed: urllib raises its 3xx as an HTTPError."""

    def redirect_request(self, *args: Any, **kwargs: Any) -> None:
        return None


class DropAuthOnRedirect(urllib.request.HTTPRedirectHandler):
    """A redirect to another host drops the Authorization header (a signed blob-storage URL refuses a request that also
    carries the API's bearer token): the token stays on the host it was given for."""

    def redirect_request(self, req: urllib.request.Request, fp: Any, code: int, msg: str, headers: Any,
                         newurl: str) -> Optional[urllib.request.Request]:
        new = super().redirect_request(req, fp, code, msg, headers, newurl)
        if new is not None and urllib.parse.urlsplit(newurl).netloc != urllib.parse.urlsplit(req.full_url).netloc:
            for name in list(new.headers):
                if name.lower() == "authorization":
                    del new.headers[name]
            new.unredirected_hdrs.pop("Authorization", None)
        return new


def http_request(url: str, data: Optional[bytes] = None, method: Optional[str] = None,
                 headers: Optional[Mapping[str, str]] = None) -> urllib.request.Request:
    """An HTTP request for the openers below: the tools build it here, so a test's opener reads its url, data, method
    and headers."""
    return urllib.request.Request(url, data=data, method=method, headers=dict(headers or {}))


def no_redirect_opener(proxy: Optional[str] = None) -> Any:
    """An opener that follows no redirect, sending through `proxy` (an http URL, credentials in it) when one is given."""
    handlers: List[Any] = [NoRedirect()]
    if proxy:
        handlers.append(urllib.request.ProxyHandler({"https": proxy, "http": proxy}))
    return urllib.request.build_opener(*handlers)


def open_no_redirect(request: urllib.request.Request, timeout: Optional[float] = None) -> Any:
    """The request sent, a redirect left as the HTTPError it is; the response (a context manager)."""
    return urllib.request.build_opener(NoRedirect).open(request, timeout=timeout)


def open_dropping_auth(request: urllib.request.Request, timeout: Optional[float] = None) -> Any:
    """The request sent, redirects followed with the Authorization header kept on the original host only."""
    return urllib.request.build_opener(DropAuthOnRedirect).open(request, timeout=timeout)


def open_following(request: urllib.request.Request, timeout: Optional[float] = None) -> Any:
    """The request sent, redirects followed (urllib's default opener)."""
    return urllib.request.urlopen(request, timeout=timeout)
