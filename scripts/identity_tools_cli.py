#!/usr/bin/env python3
"""WHAT THE LOCAL IDENTITY TOOLS SHARE, AS A COMMAND (scripts/identity-tools runs this; it replaces the sourced
identity-tools.sh, whose frozen copy answers when KINOWO_IDENTITY_TOOLS_LEGACY=1): the recording cache, the captures, a ref's
tree and classpath and the verdict record (scripts/lib/identity_tooling/identity_tools.py holds those), and the JVM sequences
a tool runs under scripts/jvm-gate. A command may be named as the old function was (`identity_tree` is `tree`).

  scripts/identity-tools <command> <args...>
    capture|judgements|tree|tree-judgements|tools-hash|classpath|classpath-fresh|classpath-line|recording|recording-cached|
    recording-run|recorded|newest-recording|takes-download|main-ci-over|measure-branch|what-if-verdicts-file|
    what-if-record-verdict|what-if-verdicts      scripts/lib/identity_tooling/identity_tools.py's, its header says each
    push-measure-branch <remote> <commit> <branch>   the commit pushed as refs/heads/<branch> (git's words on stderr), one
                         such push at a time on this machine; stdout: the remote's reason when it failed ("remote
                         rejected (unable to migrate objects to permanent storage)"), else empty
    locked <name> <command...>    the command (or a command of this tool) run while no other agent runs one under <name>:
                         scripts/jvm-gate's `lock`, free the moment the command and what it started have ended; a live
                         holder is waited for $KINOWO_IDENTITY_LOCK_WAIT seconds (3600), then this fails naming the lock
    java-slotted <label> <tree> <log> <java args...>   `java` as every identity tool runs it (java-words), run in <tree> under
                         a JVM slot of its own, its stdout and stderr into <log>
    java-slotted-to <label> <tree> <stdout> <stderr> <java args...>   the same, its stdout into <stdout> and its stderr into
                         <stderr>: `-` this call's own, a stderr of `&1` with the stdout
    kept-jvm-start <label> <tree> <log> <pid file> <keeper log> <keeper> <java args...>   a KEPT JVM started in <tree>, its
                         pid in <pid file>, outliving this call; its slot handed to `<keeper> --keep-served <pid>`
    kept-jvm-request <label> <job> <log> <socket> <args...>   one request to a kept JVM under a cores ticket of its own, its
                         answer into <log> (`-`: on stdout as it streams); the request's status, 111 / 112 as kept-jvm-call's
    kept-jvm-call <socket> <args...>   one request to a kept JVM; 111 when nothing listens, 112 when it went away
    java-words           the JVM every identity tool runs in, one word a line (English number formats, headless, a share of the cores)
    log <message...>     `[$IDENTITY_TOOL] message` on stderr
    redirect --out O --err E --cd D -- <command...>   (internal: the wrapped command of a slot) <command> run in D, its streams as above

  The settings (environment): IDENTITY_REPO (default this checkout), IDENTITY_TOOL (default identity), IDENTITY_FILLS,
  KINOWO_IDENTITY_CACHE, KINOWO_GH, KINOWO_GH_REPO, KINOWO_IDENTITY_LOCK_WAIT.
Exit: the command's own; 64 usage."""
from __future__ import annotations

import os
import subprocess
import sys
from typing import Dict, List, MutableMapping, NoReturn, Sequence

SCRIPTS = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(SCRIPTS, "lib"))
from identity_tooling import identity_tools  # noqa: E402
from identity_tooling.ci import identity_gate_commands as gate_commands, identity_jvm, kept_jvm_call  # noqa: E402
from processes import tool_python  # noqa: E402

GATE = os.path.join(SCRIPTS, "jvm-gate")
OWN = ["capture", "judgements", "tree", "tree-judgements", "tools-hash", "classpath", "classpath-fresh", "classpath-line",
       "recording", "recording-cached", "recording-run", "recorded", "newest-recording", "takes-download", "main-ci-over",
       "measure-branch", "what-if-verdicts-file", "what-if-record-verdict", "what-if-verdicts", "push-measure-branch"]
OTHERS = ["locked", "java-slotted", "java-slotted-to", "kept-jvm-start", "kept-jvm-request", "kept-jvm-call", "java-words",
          "log", "redirect"]
IDENTITY_KEYS = ("IDENTITY_REPO", "IDENTITY_TOOL", "IDENTITY_FILLS", "KINOWO_IDENTITY_CACHE")


def named(command: str) -> str:
    """The command a name asks for: `identity_tree` and `what_if_verdicts` are `tree` and `what-if-verdicts`."""
    name = command.replace("_", "-")
    return name[len("identity-"):] if name.startswith("identity-") else name


def settings(env: MutableMapping[str, str]) -> Dict[str, str]:
    """What the commands and the tools they start read: the repository, the tool's name, the fills and the cache."""
    repo = env.get("IDENTITY_REPO") or os.path.dirname(SCRIPTS)
    cache = env.get("KINOWO_IDENTITY_CACHE") or os.path.join(os.path.expanduser("~"), ".cache", "kinowo-identity")
    return {"IDENTITY_REPO": repo, "IDENTITY_TOOL": env.get("IDENTITY_TOOL") or "identity",
            "IDENTITY_FILLS": env.get("IDENTITY_FILLS") or "", "KINOWO_IDENTITY_CACHE": cache}


def own_command(command: Sequence[str]) -> List[str]:
    """The command as a process this tool starts: one of this tool's own (a function of the old library) or any program."""
    mine = command and named(command[0]) in OWN + OTHERS
    return tool_python.isolated(os.path.abspath(__file__), *command, python=sys.executable) if mine else list(command)


def cpu_option() -> str:
    return subprocess.run([GATE, "cpu-options"], capture_output=True, text=True, check=False).stdout.strip()


def execute(argv: List[str], env: MutableMapping[str, str]) -> NoReturn:
    os.execvpe(argv[0], argv, env)


def redirect(args: Sequence[str]) -> int:
    """`cd D && exec <command> > O 2> E` (`-` keeps this process's stream, `&1` sends the stderr where the stdout goes)."""
    options, command = _split(args)
    if options.get("--out", "-") != "-":
        os.dup2(os.open(options["--out"], os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o644), 1)
    err = options.get("--err", "-")
    if err == "&1":
        os.dup2(1, 2)
    elif err != "-":
        os.dup2(os.open(err, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o644), 2)
    os.chdir(options.get("--cd", "."))
    os.execvp(command[0], command)
    return 127


def _split(args: Sequence[str]):
    options: Dict[str, str] = {}
    i = 0
    while i < len(args) and args[i] != "--":
        options[args[i]] = args[i + 1]
        i += 2
    return options, list(args[i + 1:])


def run(argv: List[str], env: MutableMapping[str, str]) -> int:
    if not argv:
        sys.stderr.write("usage: identity-tools <command> <args...> (see the header)\n")
        return 64
    command, args = named(argv[0]), argv[1:]
    mine = settings(env)
    env.update(mine)
    if command in OWN:
        return identity_tools.main([command, *args]) if command != "push-measure-branch" else pushed(args, env)
    if command == "redirect":
        return redirect(args)
    if command == "java-words":
        print("\n".join(identity_jvm.java_words(cpu_option())))
        return 0
    if command == "log":
        sys.stderr.write(f"[{mine['IDENTITY_TOOL']}] {' '.join(args)}\n")
        return 0
    if command == "kept-jvm-call" and args:
        return kept_jvm_call.call(args[0], args[1:])
    return sequence(command, args, mine, env)


def pushed(args: Sequence[str], env: MutableMapping[str, str]) -> int:
    reason = os.path.join(env.get("TMPDIR") or "/tmp", f"identity-push-reason.{os.getpid()}")
    answer = os.fdopen(os.dup(1), "w")  # the command's stdout: identity_tools.main sends fd 1 to stderr, as the shell's `>&2`
    try:
        status = identity_tools.main(["push-measure-branch", reason, *args])
        if os.path.exists(reason):
            with open(reason) as f:
                answer.write(f.read().strip() + "\n")
        answer.flush()
        return status
    finally:
        if os.path.exists(reason):
            os.remove(reason)


class Sequences:
    """The argv of each JVM sequence: scripts/jvm-gate wrapping the command (this process then becomes it)."""

    def __init__(self, mine: Dict[str, str], env: MutableMapping[str, str]) -> None:
        self.mine, self.env = mine, env
        self.cli = os.path.abspath(__file__)

    def locked(self, args: Sequence[str]) -> List[str]:
        name = args[0]
        lock_file = os.path.join(self.mine["KINOWO_IDENTITY_CACHE"], "locks", name + ".flock")
        return gate_commands.lock(GATE, lock_file, name, self.env.get("KINOWO_IDENTITY_LOCK_WAIT") or "3600",
                                  self.mine["IDENTITY_TOOL"], own_command(args[1:]))

    def java_slotted(self, args: Sequence[str]) -> List[str]:
        return self.slotted(args[0], args[1], args[2], "&1", args[3:])

    def java_slotted_to(self, args: Sequence[str]) -> List[str]:
        return self.slotted(args[0], args[1], args[2], args[3], args[4:])

    def slotted(self, label: str, tree: str, out: str, err: str, java: Sequence[str]) -> List[str]:
        return gate_commands.slotted(GATE, label, gate_commands.redirected(
            self.cli, out, err, tree, [*identity_jvm.java_words(cpu_option()), *java]))

    def kept_jvm_start(self, args: Sequence[str]) -> List[str]:
        label, tree, log, pid, keeper_log, keeper, *java = args
        return gate_commands.kept(GATE, label, tree, gate_commands.KeptFiles(log, pid, keeper_log), keeper,
                                  self.mine["IDENTITY_REPO"], [*identity_jvm.java_words(cpu_option()), *java])

    def kept_jvm_request(self, args: Sequence[str]) -> List[str]:
        label, job, log, sock, *rest = args
        call = tool_python.isolated(self.cli, "kept-jvm-call", sock, *rest, python=sys.executable)
        return gate_commands.requested(GATE, label, job, call if log == "-" else
                                       gate_commands.redirected(self.cli, log, "&1", ".", call))


# the sequences and the fewest arguments each takes
SEQUENCES = {"locked": 2, "java-slotted": 3, "java-slotted-to": 4, "kept-jvm-start": 6, "kept-jvm-request": 4}


def sequence(command: str, args: Sequence[str], mine: Dict[str, str], env: MutableMapping[str, str]) -> int:
    """The JVM sequence the command names, this process becoming scripts/jvm-gate wrapping it (its status the call's)."""
    if len(args) < SEQUENCES.get(command, 1 << 30):
        sys.stderr.write(f"identity-tools: no command {command}, or too few arguments (see the header)\n")
        return 64
    execute(getattr(Sequences(mine, env), command.replace("-", "_"))(args), env)


if __name__ == "__main__":
    sys.exit(run(sys.argv[1:], os.environ))
