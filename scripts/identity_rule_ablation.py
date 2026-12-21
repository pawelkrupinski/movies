#!/usr/bin/env python3
"""RULE ABLATION: which identity and title rules move takes when switched off, over recorded corpora.

Each round resolves a plan of configurations (integration.IdentityRuleAblation, one sbt run per recording and chunk),
each configuration one BATCH of rules switched off together; a batch whose takes moved is split in two for the next
round, until each mover is one rule. A batch that moved nothing clears every rule in it at once. The moves are judged
by identity_measure.classify against the judgements, so every rule ends with: cure (a wrong take fixed), right-lost,
right->wrong, new-wrong, gained-right, and the unjudged rest, summed over every recording and country.

Rules (--kinds): every title rule in code (`title:<id>`, from the run's title-rules.tsv; each resolved only in the
countries it applies to), and every identity rule the baseline's trace names (`accept:`, `veto:`, `join:`, `apart:`), but not the
learned ones (`learned-*`: the refit's, not code's) nor `refused:`/`pooled:`/`format:` (reasons, a pooled rule is its
`accept:` rule, the format peel is no rule). A veto whose id carries a film or a feed (`...-namesake-1382513-is`) is
ablated as its family (`veto:...-namesake-*`).

Rounds are kept under <out>/round-N/<recording>/ and a finished configuration is never resolved again, so a stopped
run resumes where it stopped -- one cut off at its --deadline-minutes, too: it ends the sbt run, keeps its state, and
exits 0 (a CI row stops inside its step's bound, and the next dispatch's resume-run carries on). Each sbt run takes the heavy-build lock (--lock) and runs niced.
"""

import argparse
import io
import json
import os
import re
import signal
import subprocess
import sys
from collections import Counter, defaultdict
from itertools import filterfalse
from datetime import datetime, timezone
from typing import Any, Callable, Dict, Iterable, List, Mapping, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "ci"))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from tool_process import group_alive  # noqa: E402
import identity_measure as measure  # noqa: E402
from identity_judgements import read as read_judgements  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from file_content import has_content  # noqa: E402
from identity_ablation_shards import merge, shard_of, shard_states  # noqa: E402
from identity_rule_ablation_values import (  # noqa: E402
    GroupWait, countries_in, gate_argv, group_wait, moves_paths, noisy_labels, parse_fired, parse_moves,
    parse_title_rules, progress_text, reach, report_text, total)

IDENTITY_KINDS = ("accept:", "veto:", "join:", "apart:")

Config = Dict[str, Any]   # one ablation configuration: id, rules, countries (None: every one), and a split's parentMoved
Outcome = Dict[str, Any]  # what a configuration moved: the buckets' counts, moved, where, examples


# ── which rules ──────────────────────────────────────────────────────────────────────────────────────────────────────

def family(rule: str) -> str:
    """The name a rule is ablated by: a veto naming a film or a feed by id is ablated as its whole family."""
    if not rule.startswith("veto:"):
        return rule
    m = re.match(r"^(veto:.*?)-(?:\d|p-https|cineamo-|tmdb-)", rule)
    return m.group(1) + "-*" if m else rule


def identity_rules(fired: Mapping[str, int]) -> Dict[str, int]:
    """The identity rules to ablate, from the baseline's fired counts {rule: listings}: {name: listings}."""
    out: Dict[str, int] = defaultdict(int)
    for rule, n in fired.items():
        if rule.startswith("pooled:"):  # a pooled rule is switched off as the acceptance rule it is
            rule = "accept:" + rule[len("pooled:"):]
        if not rule.startswith(IDENTITY_KINDS) or "learned-" in rule:
            continue
        out[family(rule)] += n
    return dict(out)


def lines_of(text: str) -> io.StringIO:
    """The text as `open(path)` iterated it: lines, universal newlines."""
    return io.StringIO(text, newline=None)


def read_title_rules(files: Files, path: str) -> Dict[str, Optional[Set[str]]]:
    """{"title:<id>": set of country codes, or None for every country} from title-rules.tsv."""
    return parse_title_rules(lines_of(files.read_text(path)))


def read_fired(files: Files, path: str) -> Dict[str, int]:
    if not files.exists(path):
        return {}
    return parse_fired(lines_of(files.read_text(path)))


# ── batches and bisection ────────────────────────────────────────────────────────────────────────────────────────────

def batches(rules: Iterable[str], countries_of: Callable[[str], Optional[Iterable[str]]], fired: Mapping[str, int],
            hot_size: int, cold_size: int, prefix: str = "b") -> List[Config]:
    """The first round's configurations: rules grouped by the countries they reach and whether any baseline listing
    fires them (a rule no listing fires rarely moves anything, so those go in larger batches), each group cut into
    batches. [{"id", "rules", "countries"}], countries None meaning every one."""
    groups: Dict[Tuple[str, str, bool], List[str]] = defaultdict(list)
    for rule in sorted(rules):
        cs = countries_of(rule)
        key = (rule.split(":", 1)[0], ",".join(sorted(cs)) if cs else "*", bool(fired.get(rule)))
        groups[key].append(rule)
    cut = [(cs, rs[i:i + size]) for (_kind, cs, hot), rs in sorted(groups.items())
           for size in [hot_size if hot else cold_size] for i in range(0, len(rs), size)]
    return [{"id": f"{prefix}{n:03d}", "rules": rules_of, "countries": None if cs == "*" else cs.split(",")}
            for n, (cs, rules_of) in enumerate(cut, 1)]


def halves(config: Config) -> List[Config]:
    rs = config["rules"]
    mid = len(rs) // 2
    return [dict(config, id=config["id"] + "a", rules=rs[:mid]), dict(config, id=config["id"] + "b", rules=rs[mid:])]


def next_round(results: Dict[str, Outcome], configs: List[Config]) -> Tuple[List[Config], Dict[str, Outcome], List[Tuple[List[str], Any]]]:
    """(the next round's configurations, the rules settled this round {rule: outcome}, interactions [(rules, outcome)]).
    A batch that moved nothing settles each of its rules as zero; a single rule that moved settles as its outcome; a
    larger batch that moved splits in two. Two halves that both moved nothing while their parent moved are an
    INTERACTION (rules standing in for one another): settled as such, never split further."""
    nxt: List[Config] = []
    settled: Dict[str, Outcome] = {}
    for c in configs:
        out = results[c["id"]]
        if total(out) == 0:
            settled.update({r: out for r in c["rules"]})
        elif len(c["rules"]) == 1:
            settled[c["rules"][0]] = out
        else:
            nxt += halves(c)
    for n in nxt:
        n["parentMoved"] = results[n["id"][:-1]]
    return nxt, settled, _interactions(results, configs)


def _interactions(results: Dict[str, Outcome], configs: List[Config]) -> List[Tuple[List[str], Any]]:
    """A parent split last round whose two halves both moved nothing: [(the rules of both, what the parent moved)]."""
    by_id = {c["id"]: c for c in configs}
    pairs = [(c, by_id[c["id"][:-1] + "b"]) for c in configs if c["id"].endswith("a") and c["id"][:-1] + "b" in by_id]
    return [(c["rules"] + sib["rules"], c["parentMoved"]) for c, sib in pairs
            if total(results[c["id"]]) == 0 and total(results[sib["id"]]) == 0 and c.get("parentMoved")]


# ── outcomes ─────────────────────────────────────────────────────────────────────────────────────────────────────────

def empty_outcome() -> Outcome:
    return {b: 0 for b in measure.BUCKETS} | {"moved": 0, "where": {}, "examples": []}


def add(outcome: Outcome, cc_label: str, buckets: Mapping[str, List[Dict[str, Any]]]) -> None:
    n = sum(len(ms) for ms in buckets.values())
    outcome["moved"] += n
    if n:
        outcome["where"][cc_label] = outcome["where"].get(cc_label, 0) + n
    for b, ms in buckets.items():
        outcome[b] += len(ms)
        for m in ms:
            if b != "unjudged" and len(outcome["examples"]) < 6:
                outcome["examples"].append(f"{cc_label} {b}: {m['venue']} | {m['rawTitle']}: {m['before']} -> {m['after']}")


def judge_moves(files: Files, path: str, cc: str, rows: List[Any]) -> Dict[str, List[Dict[str, Any]]]:
    """identity_measure's buckets for one moves-<cc>.jsonl: each move's baseline and head take, judged."""
    base, head = parse_moves(lines_of(files.read_text(path)))
    return measure.classify(cc, base, head, rows)


# ── running ──────────────────────────────────────────────────────────────────────────────────────────────────────────

def recording_countries(files: Files, pair: str) -> List[str]:
    return countries_in(files.list(pair))


class Deadline(Exception):
    """The run's --deadline-minutes passed: stop where it stands; every configuration resolved so far is kept."""


def run_plan(files: Files, repo: str, recording: str, pair: str, configs: List[Config], out: str, lock: str, chunk: int, log: str,
             past_deadline: Callable[[], bool] = lambda: False) -> None:
    """Resolve `configs` over one recording, `chunk` configurations per sbt run (each run takes the lock anew)."""
    ccs = recording_countries(files, pair)
    chunks = _chunks(configs, ccs, chunk, lambda c, cc: files.exists(os.path.join(out, c["id"], f"done-{cc}")),
                     files.exists(os.path.join(out, "base")))
    for i, part in enumerate(chunks):
        if past_deadline():
            raise Deadline()
        wanted = wanted_countries(part, ccs)
        plan = _write_plan(files, out, i, part)
        command = (f"worker/IntegrationTest/runMain integration.IdentityRuleAblation --plan {plan} --out {out} "
                   f"--full {','.join(wanted)} --corpus-dir {pair}/corpus --fixtures {pair}")
        argv = gate(files, lock) + sbt_argv(repo, command)
        print(f"[ablation] {recording}: chunk {i + 1}/{len(chunks)}, {len(part)} configurations, countries {','.join(wanted)}", flush=True)
        status = relay(files, argv, repo, log, past_deadline=past_deadline)
        if status != 0:
            raise SystemExit(f"[ablation] {recording}: sbt run failed (exit {status}), log {log}")


def wanted_countries(part: List[Config], ccs: List[str]) -> List[str]:
    """The countries a chunk's configurations reach, sorted; every country when they reach none."""
    return sorted({cc for c in part for cc in reach(c, ccs)}) or ccs


def _chunks(configs: List[Dict[str, Any]], ccs: List[str], chunk: int, done: Callable[[Dict[str, Any], str], bool],
            base_done: bool) -> List[List[Dict[str, Any]]]:
    """The configurations not yet resolved (`done` per country), `chunk` to a run; one empty run when nothing is left and
    no base was resolved."""
    todo = [c for c in configs if not all(done(c, cc) for cc in reach(c, ccs))]
    return [todo[i:i + chunk] for i in range(0, len(todo), chunk)] or ([] if base_done else [[]])


def _plan_json(part: List[Dict[str, Any]]) -> Dict[str, Any]:
    return {"configs": [{"id": c["id"], "rules": c["rules"], **({"countries": c["countries"]} if c["countries"] else {})}
                        for c in part]}


def _write_plan(files: Files, out: str, i: int, part: List[Dict[str, Any]]) -> str:
    plan = os.path.join(out, f"plan-{i}.json")
    files.write_text(plan, json.dumps(_plan_json(part)))
    return plan


def utc_time() -> str:
    return datetime.fromtimestamp(machine.wall(), timezone.utc).strftime("%H:%M:%SZ")


def relay(files: Files, argv: Sequence[str], cwd: str, log: str, now: Callable[[], str] = utc_time,
          past_deadline: Callable[[], bool] = lambda: False) -> int:
    """Run `argv`, its whole output appended to `log` and its progress -- IdentityRuleAblation's `[ablation <cc>] ...`
    line per configuration and `[<cc>] FAILED: ...` -- printed as it comes, timed: a row cut off mid-run still shows in
    its job log how far it got (run 3559 timed out with every line of it in a log whose upload the timeout cancelled).
    Its stdin is closed, never this process's terminal (a background process group touching the tty, as sbt's launcher
    does with stty, is stopped); it leads a process group of its own, which past the deadline (read at each line) it ends,
    raising Deadline."""
    how = machine.Ran(cwd, None, machine.PIPE, machine.STDOUT)
    with machine.spawn(argv, how, own_group=True) as p:
        assert p.stdout is not None  # stdout=PIPE
        lines = io.TextIOWrapper(p.stdout, encoding="utf-8", errors="replace")
        if follow(lines, lambda line: files.append_text(log, line), now, past_deadline):
            end_group(p)
            raise Deadline()
        return p.wait()


def follow(lines: Iterable[str], record: Callable[[str], None], now: Callable[[], str], past_deadline: Callable[[], bool]) -> bool:
    """Each line of the run to the log, its progress printed timed; whether the deadline passed (read at each line) first."""
    for line in lines:
        record(line)
        shown = progress_text(line)
        if shown:
            print(f"{now()} {shown}", flush=True)
        if past_deadline():
            return True
    return False


def end_group(p: "subprocess.Popen[bytes]", grace: float = 30) -> None:
    """TERM the process group `p` leads, KILL it after `grace` seconds; return once every member is gone, not only `p`:
    the leader dying first left a member still running (Main #2583: the test's `sleep` alive after relay raised)."""
    if send_to_group(p, signal.SIGTERM):
        kill_group_unless_gone(p, grace)


def kill_group_unless_gone(p: "subprocess.Popen[bytes]", grace: float) -> None:
    """The group `p` leads, TERMed, KILLed when `grace` seconds did not end it."""
    if not group_gone(p, grace):
        send_to_group(p, signal.SIGKILL)
        group_gone(p, 5)


def send_to_group(p: "subprocess.Popen[bytes]", sig: int) -> bool:
    """Send `sig` to the group `p` leads (it made it: own_group); False when none is left to receive it. macOS answers
    EPERM, not ESRCH, for a group of only zombies (the leader exiting just before the kill, under load), so any OSError
    means the group is gone, as in tool_process.group_alive."""
    return machine.send(p.pid, sig, group=True)


def group_gone(p: "subprocess.Popen[bytes]", seconds: float) -> bool:
    """Whether the process group `p` leads has no member left within `seconds` (`p` itself reaped)."""
    until = machine.monotonic() + seconds
    while (state := group_state(p, until)) is GroupWait.KEEP_WAITING:
        machine.sleep(0.05)
    return state is GroupWait.GONE


def group_state(p: "subprocess.Popen[bytes]", until: float) -> GroupWait:
    p.poll()
    return group_wait(group_alive(p.pid), machine.monotonic(), until)


def sbt_argv(repo: str, command: str) -> List[str]:
    """The sbt run of `command`: against the MongoDB MONGODB_URI names when one is set (CI's), else in a mongod of its
    own (scripts/it-local.sh, the laptop's), niced either way."""
    if machine.environment().get("MONGODB_URI"):
        return ["nice", "-n", "10", "sbt", command]
    return ["nice", "-n", "10", os.path.join(repo, "scripts", "it-local.sh"), command]


def run_recordings(files: Files, repo: str, recordings: Mapping[str, str], configs: List[Config], round_dir: str, lock: str,
                   chunk: int, out: str, past_deadline: Callable[[], bool] = lambda: False) -> None:
    """run_plan over every recording, ONE AFTER ANOTHER: two sbt runs in one checkout collide on its server socket
    ("ServerAlreadyBootingException: Address already in use") and its compile output."""
    for rec, pair in recordings.items():
        run_plan(files, repo, rec, pair, configs, os.path.join(round_dir, rec), lock, chunk, os.path.join(out, f"sbt-{rec}.log"), past_deadline)


def gate(files: Files, lock: str) -> List[str]:
    """What an sbt run is wrapped in (`gate_argv`): the --lock path, an executable file or not, is read here."""
    return gate_argv(lock, files.is_file(lock) and os.access(lock, os.X_OK))


def outcomes(files: Files, configs: List[Config], round_dir: str, recordings: Mapping[str, str], rows: List[Any]) -> Dict[str, Outcome]:
    """{config id: outcome} summed over every recording and the countries each configuration reaches."""
    out = {c["id"]: empty_outcome() for c in configs}
    countries = {rec: recording_countries(files, pair) for rec, pair in recordings.items()}
    expected = moves_paths(configs, round_dir, countries)
    require_present(files, [path for _config, _label, _cc, path in expected])
    for config_id, label, cc, path in expected:
        add(out[config_id], label, judge_moves(files, path, cc, rows))
    return out


def require_present(files: Files, paths: List[str]) -> None:
    missing = next(filterfalse(files.exists, paths), None)
    if missing:
        raise SystemExit(f"[ablation] {missing} missing: the run did not finish")


def determinism(files: Files, round_dir: str, recordings: Mapping[str, str]) -> List[str]:
    """Moves of the second baseline: any is noise the whole ablation would read as moves."""
    countries = {rec: recording_countries(files, pair) for rec, pair in recordings.items()}
    return noisy_labels(round_dir, countries, lambda path: has_content(files, path))


DOCSTRING = __doc__ or ""  # None under python -OO


def parse_arguments(argv: Optional[Sequence[str]]) -> argparse.Namespace:
    p = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    p.add_argument("--recordings", default="38713274617,573,528")
    p.add_argument("--out", required=True)
    p.add_argument("--judgements", default=None)
    p.add_argument("--lock", default=machine.environment().get("KINOWO_HEAVY_LOCK", ""))
    p.add_argument("--hot", type=int, default=8, help="batch size of rules a baseline listing fires")
    p.add_argument("--cold", type=int, default=48, help="batch size of rules none fires")
    p.add_argument("--chunk", type=int, default=25, help="configurations per sbt run")
    p.add_argument("--only", default="", help="comma-separated rule names: ablate these alone")
    p.add_argument("--kinds", default="title", help="the kinds of rule ablated, comma-separated: title, accept, veto, join, apart")
    p.add_argument("--shard", default="", help="I/N: bisect only every N-th first-round batch, from the I-th (a CI row's)")
    p.add_argument("--max-rounds", type=int, default=0, help="stop after this many bisection rounds (0: until settled); a later run with the same --out resumes from its state.json")
    p.add_argument("--deadline-minutes", type=float, default=0, help="stop a round's sbt run this many minutes in, keeping its state for a resumed run (0: none)")
    p.add_argument("--merge", metavar="DIR", help="the shards' downloaded artifacts: merge every state.json under DIR into one report in --out, run nothing")
    return p.parse_args(argv)


def write_merged(files: Files, out: str, paths: List[str]) -> Dict[str, Any]:
    """The shards' states merged into one, written with its report to `out`."""
    state: Dict[str, Any] = merge([json.loads(files.read_text(path)) for path in paths])
    files.write_text(os.path.join(out, "state.json"), json.dumps(state, indent=1))
    write_report(files, state, os.path.join(out, "report.md"))
    return state


def merge_shards(files: Files, a: argparse.Namespace) -> int:
    """--merge: every shard's state.json under DIR in one state and report; nothing is run."""
    states = shard_states(files, a.merge)
    if not states:
        print(f"[ablation] no shard state.json under {a.merge}: no row uploaded its state", file=sys.stderr)
        return 1
    state = write_merged(files, a.out, states)
    print(f"[ablation] merged {len(states)} shards: {len(state['settled'])} rules settled, {len(state['pending'])} unsettled")
    return 0  # configurations left are a sweep's next dispatch (resume-run), not a failure: every `rounds`-bounded row leaves some


def baseline_fired(files: Files, a: argparse.Namespace, r0: str, recordings: Dict[str, str]) -> Tuple[Counter[str], Dict[str, Any]]:
    """The rules the baselines fire, over every recording and country, and the title rules read last."""
    fired: Counter[str] = Counter()
    title_countries: Dict[str, Any] = {}
    for rec in recordings:
        title_countries = read_title_rules(files, os.path.join(r0, rec, "title-rules.tsv"))
        for cc in recording_countries(files, recordings[rec]):
            fired.update(read_fired(files, os.path.join(r0, rec, "base", f"fired-{cc}.tsv")))
    return fired, title_countries


def first_round(files: Files, a: argparse.Namespace, repo: str, recordings: Dict[str, str], state: Dict[str, Any], save: Callable[[], None]) -> None:
    """Round 0: the baselines alone (their fired rules choose the batches; base-again proves the replay deterministic)."""
    r0 = os.path.join(a.out, "round-0")
    run_recordings(files, repo, recordings, [], r0, a.lock, a.chunk, a.out)
    noisy = determinism(files, r0, recordings)
    if noisy:
        raise SystemExit(f"[ablation] the baseline moved on a second resolve in {noisy}: the replay is not deterministic")
    fired, title_countries = baseline_fired(files, a, r0, recordings)
    state["fired"], state["pending"] = first_batches(a, fired, title_countries)
    state["round"] = 1
    save()


def first_batches(a: argparse.Namespace, fired: Dict[str, int], title_countries: Dict[str, Any]) -> Tuple[Dict[str, int], Any]:
    """The round-0 outcome's state: each rule ablated -> the listings its baseline fires (a title rule's own count, else its
    identity rule's), and this shard's pending batches. --kinds picks the rule kinds, --only the named rules."""
    kinds = a.kinds.split(",")
    rules = dict(title_countries) if "title" in kinds else {}
    idfired = identity_rules(fired)
    rules.update({r: None for r in idfired if r.split(":", 1)[0] in kinds})
    if a.only:
        rules = {r: rules.get(r) for r in a.only.split(",")}
    fired_rules = {r: fired.get(r, 0) or idfired.get(r, 0) for r in rules}
    return fired_rules, shard_of(batches(rules, lambda r: rules[r], fired_rules, a.hot, a.cold), a.shard)


def main(argv: Optional[Sequence[str]], files: Files) -> int:
    a = parse_arguments(argv)
    started = machine.monotonic()
    if a.merge is not None:
        return merge_shards(files, a)
    repo = os.path.dirname(HERE)
    cache = machine.environment().get("KINOWO_IDENTITY_CACHE", os.path.expanduser("~/.cache/kinowo-identity"))
    recordings = {r: os.path.join(cache, "recordings", r, "pair", "test", "resources", "fixtures") for r in a.recordings.split(",")}
    rows = read_judgements(files, a.judgements or os.path.join(repo, "test", "resources", "fixtures", "identity-judgements.tsv"))
    state_path = os.path.join(a.out, "state.json")
    state: Dict[str, Any] = json.loads(files.read_text(state_path)) if files.exists(state_path) else {"round": 0, "settled": {}, "interactions": [], "pending": None}

    def save() -> None:
        files.replace_text(state_path, json.dumps(state, indent=1))

    if state["pending"] is None:  # a resumed state has chosen its batches already, and every later round resolves its own baseline
        first_round(files, a, repo, recordings, state, save)
    # read from round 1 only: a round-0 cut would leave baselines (fired-<cc>.tsv) a resumed run does not carry
    past_deadline = (lambda: machine.monotonic() - started > a.deadline_minutes * 60) if a.deadline_minutes else (lambda: False)
    try:
        resolve_rounds(files, a, repo, recordings, rows, state, save, past_deadline)
    except Deadline:
        save()
        write_report(files, state, os.path.join(a.out, "report.md"))
        print(f"::notice::[ablation] stopped at the {a.deadline_minutes:g}-minute deadline in round {state['round']} "
              f"({len(state['pending'] or [])} configurations); a run with resume-run naming this one carries on from its last "
              f"resolved configuration", flush=True)
        return 0
    write_report(files, state, os.path.join(a.out, "report.md"))
    left = f", {len(state['pending'])} configurations left for a resumed run" if state["pending"] else ""
    print(f"[ablation] done: {len(state['settled'])} rules settled{left}, report {os.path.join(a.out, 'report.md')}")
    return 0


def resolve_rounds(files: Files, a: argparse.Namespace, repo: str, recordings: Dict[str, str], rows: List[Any], state: Dict[str, Any],
                   save: Callable[[], None], past_deadline: Callable[[], bool]) -> None:
    """Resolve the pending rounds, up to --max-rounds, saving the state after each."""
    rounds = 0
    while another_round(state["pending"], a.max_rounds, rounds):
        rounds += 1
        resolve_round(files, a, repo, recordings, rows, state, past_deadline)
        save()


def another_round(pending: List[Any], max_rounds: int, rounds_done: int) -> bool:
    """Whether a round is left to resolve: configurations pending, and under --max-rounds (0: no limit)."""
    return bool(pending) and (not max_rounds or rounds_done < max_rounds)


def round_header(round_number: int, configs: List[Any]) -> str:
    """The line announcing a round: its configurations and the rules they ablate."""
    return f"[ablation] round {round_number}: {len(configs)} configurations, {sum(len(c['rules']) for c in configs)} rules"


def record_round(state: Dict[str, Any], settled: Dict[str, Outcome], interactions: List[Any], pending: List[Any]) -> None:
    """The round's findings into the state, the next round's configurations pending."""
    state["settled"].update(settled)
    state["interactions"] += [{"rules": rs, "outcome": o} for rs, o in interactions]
    state["pending"] = pending
    state["round"] += 1


def resolve_round(files: Files, a: argparse.Namespace, repo: str, recordings: Dict[str, str], rows: List[Any],
                  state: Dict[str, Any], past_deadline: Callable[[], bool]) -> None:
    """Resolve the pending configurations over every recording, held to the baseline's determinism, into the state."""
    configs = state["pending"]
    rd = os.path.join(a.out, f"round-{state['round']}")
    print(round_header(state["round"], configs), flush=True)
    run_recordings(files, repo, recordings, configs, rd, a.lock, a.chunk, a.out, past_deadline)
    noisy = determinism(files, rd, recordings)
    if noisy:
        raise SystemExit(f"[ablation] round {state['round']}: the baseline moved on a second resolve in {noisy}")
    nxt, settled, interactions = next_round(outcomes(files, configs, rd, recordings, rows), configs)
    record_round(state, settled, interactions, nxt)


def write_report(files: Files, state: Dict[str, Any], path: str) -> None:
    files.write_text(path, report_text(state))


if __name__ == "__main__":
    sys.exit(main(None, Files.here()))
