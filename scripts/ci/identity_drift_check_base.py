"""THE BASE, per seed (identity_drift_check.py's header): the newest first-parent ancestor whose result for the seed main
STORED GREEN, else the parent (on main) or the merge-base with main (a branch); DRIFT_BASE names one outright. A base
whose identity code is the head's replays nothing (`same-code`); a stored one is read; the rest are resolved here, in a
worktree of their own, one replay a seed -- a base that does not compile stepping back to its parent (DRIFT_BASE_STEPS).
Each seed's base, and how it was had, is written to <out>/base/{base,how}-<seed>.txt."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Optional, Sequence, Tuple

import identity_drift_check_replay as replay_
import identity_drift_check_store as store_
import tool_process
from seams.tool_files import Files

# GitHub's git server leaves some of a run's simultaneous fetches silent or failing (checkout_commit.py; Identity takes
# #789: the UK row's one fetch of the history behind its depth-1 checkout failed), so a fetch is asked again
FETCH_ATTEMPTS = 3
FETCH_SECONDS = 120


def history_depth(env: Mapping[str, str]) -> int:
    """How many commits of history to fetch: DRIFT_BASE_DEPTH, 60 by default."""
    return int(env.get("DRIFT_BASE_DEPTH") or "60")


def step_limit(env: Mapping[str, str]) -> int:
    """How many parents back a base that does not compile may be stepped: DRIFT_BASE_STEPS, 3 by default."""
    return int(env.get("DRIFT_BASE_STEPS") or "3")


def stepping_ends(replayed: bool, steps: int, limit: int) -> bool:
    """Whether to stop stepping back: the seed's flips are there (the base compiled), or the steps are used up."""
    return replayed or steps >= limit


def off_main(env: Mapping[str, str]) -> bool:
    """Whether the run is on any ref but main."""
    return env.get("GITHUB_REF", "") != "refs/heads/main"


def no_parent_said(cc: str, fetched: str) -> str:
    """Why no base could be named: what the history fetch said, else that the head has no parent."""
    return f"identity drift ({cc}): could not name a base commit: {fetched or 'no parent in the fetched history'}"


def no_base(base: str, head_sha: str) -> bool:
    """Whether a merge base names no base: none, or the head itself."""
    return not base or base == head_sha


class Bases:
    def __init__(self, keys: store_.Keys, store: store_.Store, replayer: replay_.Replayer, env: Mapping[str, str],
                 out: str, files: Files) -> None:
        self.files = files
        self.keys = keys
        self.store = store
        self.replayer = replayer
        self.env = env
        self.out = out
        self.base_dir = os.path.join(out, "base")
        self.cc = keys.cc

    def git(self, *args: str, timeout: Optional[float] = None) -> tool_process.Captured:
        return self.keys.runner.capture(tool_process.Command(["git", "-C", self.keys.root, *args], self.env,
                                                             timeout=timeout))

    def commit(self, ref: str) -> str:
        done = self.git("rev-parse", "--verify", "-q", f"{ref}^{{commit}}")
        return done.stdout.strip() if done.code == 0 else ""

    def stop(self, said: str) -> replay_.Stop:
        self.replayer.say_verdict(said)
        return replay_.Stop(said)

    def write(self, name: str, text: str) -> None:
        self.files.write_text(os.path.join(self.base_dir, name), text + "\n")

    def default_base(self, head_sha: str, depth: int, fetched: str) -> str:
        """The base no stored green names; `fetched`: why the history behind the head is missing ("": it is not)."""
        named = self.env.get("DRIFT_BASE", "")
        if named:
            return self.named_base(named)
        base = self.merge_base(depth)
        unusable = no_base(base, head_sha)
        if unusable:
            base = self.parent_base(fetched)
        return base

    def named_base(self, named: str) -> str:
        """The base DRIFT_BASE names, fetched."""
        self.git("fetch", "-q", "--no-tags", "--depth=1", "origin", named, timeout=300)
        return self.commit(named) or self.fail(f"identity drift ({self.cc}): no base commit {named}")

    def merge_base(self, depth: int) -> str:
        """Off main: where the head left main ("" on main, or when main could not be fetched)."""
        if not off_main(self.env):
            return ""
        fetched = self.git("fetch", "-q", "--no-tags", "--filter=blob:none", f"--depth={depth}", "origin", "main", timeout=300)
        if fetched.code != 0:
            return ""
        return self.git("merge-base", "HEAD", "FETCH_HEAD").stdout.strip()

    def parent_base(self, fetched: str) -> str:
        """The head's parent, the base when no better one is named; the check fails (said) when it has none."""
        return self.commit("HEAD~1") or self.fail(no_parent_said(self.cc, fetched))

    def fail(self, said: str) -> str:
        raise self.stop(said)

    def ancestors(self, depth: int) -> List[Tuple[str, str]]:
        if self.env.get("DRIFT_BASE"):
            return []
        listed = self.git("rev-list", "--first-parent", f"--max-count={depth}", "HEAD~1").stdout.split()
        return [(sha, self.keys.code_of(sha)) for sha in listed]

    def choose(self, seeds: Sequence[str], head_code: str) -> None:
        """Each seed's base and how it was had -- and the bases nothing stored, resolved here."""
        depth = history_depth(self.env)
        head_sha = self.git("rev-parse", "HEAD").stdout.strip()
        default = self.default_base(head_sha, depth, self.fetch_history(head_sha, depth))
        ancestors = self.ancestors(depth)
        resolve = list(filter(lambda seed: self.choose_seed(seed, default, ancestors, head_code), seeds))
        if resolve:
            self.resolve(resolve, default)

    def fetch_history(self, head_sha: str, depth: int) -> str:
        """`depth` commits of history behind the head, a failed fetch asked again until the head's parent is here: ""
        once it is, else what the last fetch said."""
        said = ""
        for attempt in range(1, FETCH_ATTEMPTS + 1):
            done = self.git("fetch", "-q", "--no-tags", "--filter=blob:none", f"--depth={depth}", "origin", head_sha,
                            timeout=FETCH_SECONDS)
            said = fetch_failure(done, attempt, self.commit("HEAD~1"))
            if not said:
                return ""
            print(f"identity drift ({self.cc}): {said}", file=sys.stderr, flush=True)
        return f"fetching the history behind the head failed {FETCH_ATTEMPTS} times, last: {said.split(': ', 1)[-1]}"

    def choose_seed(self, seed: str, default: str, ancestors: List[Tuple[str, str]], head_code: str) -> bool:
        """Whether this seed's base is to be resolved (its base and how written either way)."""
        green = next(((sha, code) for sha, code in ancestors if self.store.stored(self.keys.asset("green", code, seed))), None)
        base, base_code = green if green else (default, self.keys.code_of(default))
        how = "stored" if green else ""
        self.write(f"base-{seed}.txt", base)
        resolve = False
        if base_code == head_code:
            how = "same-code"
        elif how == "stored" and self.fetched("green", base_code, seed):
            pass
        elif self.fetched("calc", base_code, seed):
            how = "stored"
        else:
            how = "resolved"
            self.write(f"base-{seed}.txt", default)
            if self.keys.code_of(default) == head_code:
                how = "same-code"
            else:
                resolve = True
        self.write(f"how-{seed}.txt", how)
        return resolve

    def fetched(self, kind: str, code: str, seed: str) -> bool:
        """A stored base's flips fetched, and its scenario with them where it has one."""
        if not self.store.fetch(self.keys.asset(kind, code, seed), os.path.join(self.base_dir, f"flips-{seed}.tsv")):
            return False
        self.store.fetch(self.keys.asset(f"{kind}scenario", code, seed), os.path.join(self.base_dir, f"scenario-{seed}.tsv"))
        return True

    def checkout_dir(self) -> str:
        return os.path.join(self.env.get("RUNNER_TEMP") or self.out, "drift-base-checkout")

    def compiling_base(self, base: str, steps: int, seeds: List[str]) -> str:
        """The base the first seed's replay compiles at: `base`, or its nearest ancestor that does (the parent, again)."""
        first = seeds[0]
        self.check_out(base, steps, seeds)
        self.replayer.replay(self.checkout_dir(), self.seed_dir(first), first)
        parent = self.broken_parent(base, first, steps)
        if not parent:
            return base
        print(f"::warning title=identity drift ({self.cc})::the base {base[:12]} does not compile; judged against its "
              f"parent {parent[:12]} instead", flush=True)
        return self.compiling_base(parent, steps + 1, seeds)

    def resolve(self, seeds: List[str], default: str) -> None:
        """The bases not stored, replayed here: the first seed decides whether the base compiles."""
        base = self.compiling_base(default, 0, seeds)
        for seed in seeds:
            self.store_seed(base, seed, seeds[0])
        self.git("worktree", "remove", "--force", self.checkout_dir())

    def seed_dir(self, seed: str) -> str:
        return os.path.join(self.base_dir, f"seed-{seed}")

    def check_out(self, base: str, steps: int, seeds: List[str]) -> None:
        print(f"identity drift ({self.cc}): resolving the base {base[:12]} on seed(s) {' '.join(seeds)} (none stored)",
              flush=True)
        self.git("fetch", "-q", "--no-tags", f"--depth={steps + 2}", "origin", base, timeout=300)
        self.files.remove_tree(self.checkout_dir())
        self.git("worktree", "prune")
        if self.git("worktree", "add", "-q", "--detach", self.checkout_dir(), base).code != 0:
            raise self.stop(f"identity drift ({self.cc}): could not check out the base {base}")

    def broken_parent(self, base: str, seed: str, steps: int) -> str:
        """The parent to step back to when the base did not compile (and steps are left), else ""."""
        seed_dir = self.seed_dir(seed)
        replayed = self.files.is_file(os.path.join(seed_dir, f"flips-{self.cc}.tsv"))
        done = stepping_ends(replayed, steps, step_limit(self.env))
        if done:
            return ""
        if "Compilation failed" not in replay_.tail(self.files, os.path.join(seed_dir, "sbt.log"), 10 ** 9):
            return ""
        return self.commit(f"{base}~1")

    def copy(self, source: str, target: str) -> None:
        """A replay's TSV, kept whole beside the base's other seeds (UTF-8 text, as the JVM wrote it)."""
        self.files.write_text(target, self.files.read_text(source))

    def store_seed(self, base: str, seed: str, first: str) -> None:
        self.write(f"base-{seed}.txt", base)
        seed_dir = self.seed_dir(seed)
        if seed != first:  # one seed a replay: a base from before `--seed S1,S2` reads one seed alone
            self.replayer.replay(self.checkout_dir(), seed_dir, seed)
        flips = os.path.join(seed_dir, f"flips-{self.cc}.tsv")
        if not self.files.is_file(flips):
            sys.stderr.write(replay_.tail(self.files, os.path.join(seed_dir, "sbt.log")))
            raise self.stop(f"identity drift ({self.cc}): the base's replay of seed {seed} wrote nothing, so nothing was judged")
        code = self.keys.code_of(base)
        self.copy(flips, os.path.join(self.base_dir, f"flips-{seed}.tsv"))
        self.store.keep(os.path.join(self.base_dir, f"flips-{seed}.tsv"), self.keys.asset("calc", code, seed))
        scenario = os.path.join(seed_dir, f"scenario-{self.cc}.tsv")
        if self.files.is_file(scenario) and self.files.size(scenario) > 0:  # a base from before the scenario guard has none
            self.copy(scenario, os.path.join(self.base_dir, f"scenario-{seed}.tsv"))
            self.store.keep(os.path.join(self.base_dir, f"scenario-{seed}.tsv"), self.keys.asset("calcscenario", code, seed))


def fetch_failure(done: tool_process.Captured, attempt: int, parent: str) -> str:
    """Why a fetch of the history left the head's parent missing ("": it is here, or the fetch went through)."""
    if done.code == 0 or parent:
        return ""
    error = (done.stderr.strip() or done.stdout.strip() or f"exit {done.code}").splitlines()[-1]
    return f"fetching the history behind the head failed (attempt {attempt} of {FETCH_ATTEMPTS}): {error}"
