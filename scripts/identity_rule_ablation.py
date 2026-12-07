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
import functools
import json
import os
import re
import signal
import subprocess
import sys
import time
from collections import Counter, defaultdict
from datetime import datetime, timezone
from typing import Any, Callable, Dict, List, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "ci"))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from tool_process import group_alive  # noqa: E402
import atomic  # noqa: E402
import identity_measure as measure  # noqa: E402
from identity_judgements import read as read_judgements  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from identity_ablation_shards import merge, shard_of, shard_states  # noqa: E402

IDENTITY_KINDS = ("accept:", "veto:", "join:", "apart:")
HARMFUL = ("right-lost", "right->wrong", "new-wrong")


# ── which rules ──────────────────────────────────────────────────────────────────────────────────────────────────────

def family(rule):
    """The name a rule is ablated by: a veto naming a film or a feed by id is ablated as its whole family."""
    if not rule.startswith("veto:"):
        return rule
    m = re.match(r"^(veto:.*?)-(?:\d|p-https|cineamo-|tmdb-)", rule)
    return m.group(1) + "-*" if m else rule


def identity_rules(fired):
    """The identity rules to ablate, from the baseline's fired counts {rule: listings}: {name: listings}."""
    out = defaultdict(int)
    for rule, n in fired.items():
        if rule.startswith("pooled:"):  # a pooled rule is switched off as the acceptance rule it is
            rule = "accept:" + rule[len("pooled:"):]
        if not rule.startswith(IDENTITY_KINDS) or "learned-" in rule:
            continue
        out[family(rule)] += n
    return dict(out)


def read_title_rules(path):
    """{"title:<id>": set of country codes, or None for every country} from title-rules.tsv."""
    out = {}
    with open(path, encoding="utf-8") as f:
        for line in f:
            if line.strip():
                rid, _scope, countries = line.rstrip("\n").split("\t")
                out["title:" + rid] = None if countries == "*" else set(countries.split(","))
    return out


def read_fired(path):
    out = {}
    if os.path.exists(path):
        with open(path, encoding="utf-8") as f:
            for line in f:
                if line.strip():
                    rule, n = line.rstrip("\n").rsplit("\t", 1)
                    out[rule] = int(n)
    return out


# ── batches and bisection ────────────────────────────────────────────────────────────────────────────────────────────

def batches(rules, countries_of, fired, hot_size, cold_size, prefix="b"):
    """The first round's configurations: rules grouped by the countries they reach and whether any baseline listing
    fires them (a rule no listing fires rarely moves anything, so those go in larger batches), each group cut into
    batches. [{"id", "rules", "countries"}], countries None meaning every one."""
    groups = defaultdict(list)
    for rule in sorted(rules):
        cs = countries_of(rule)
        key = (rule.split(":", 1)[0], ",".join(sorted(cs)) if cs else "*", bool(fired.get(rule)))
        groups[key].append(rule)
    cut = [(cs, rs[i:i + size]) for (_kind, cs, hot), rs in sorted(groups.items())
           for size in [hot_size if hot else cold_size] for i in range(0, len(rs), size)]
    return [{"id": f"{prefix}{n:03d}", "rules": rules_of, "countries": None if cs == "*" else cs.split(",")}
            for n, (cs, rules_of) in enumerate(cut, 1)]


def halves(config):
    rs = config["rules"]
    mid = len(rs) // 2
    return [dict(config, id=config["id"] + "a", rules=rs[:mid]), dict(config, id=config["id"] + "b", rules=rs[mid:])]


def next_round(results, configs):
    """(the next round's configurations, the rules settled this round {rule: outcome}, interactions [(rules, outcome)]).
    A batch that moved nothing settles each of its rules as zero; a single rule that moved settles as its outcome; a
    larger batch that moved splits in two. Two halves that both moved nothing while their parent moved are an
    INTERACTION (rules standing in for one another): settled as such, never split further."""
    nxt, settled = [], {}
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


def _interactions(results: Dict[str, Any], configs: List[Dict[str, Any]]) -> List[Tuple[List[str], Any]]:
    """A parent split last round whose two halves both moved nothing: [(the rules of both, what the parent moved)]."""
    by_id = {c["id"]: c for c in configs}
    pairs = [(c, by_id[c["id"][:-1] + "b"]) for c in configs if c["id"].endswith("a") and c["id"][:-1] + "b" in by_id]
    return [(c["rules"] + sib["rules"], c["parentMoved"]) for c, sib in pairs
            if total(results[c["id"]]) == 0 and total(results[sib["id"]]) == 0 and c.get("parentMoved")]


# ── outcomes ─────────────────────────────────────────────────────────────────────────────────────────────────────────

def empty_outcome():
    return {b: 0 for b in measure.BUCKETS} | {"moved": 0, "where": {}, "examples": []}


def total(outcome):
    return outcome["moved"]


def add(outcome, cc_label, buckets):
    n = sum(len(ms) for ms in buckets.values())
    outcome["moved"] += n
    if n:
        outcome["where"][cc_label] = outcome["where"].get(cc_label, 0) + n
    for b, ms in buckets.items():
        outcome[b] += len(ms)
        for m in ms:
            if b != "unjudged" and len(outcome["examples"]) < 6:
                outcome["examples"].append(f"{cc_label} {b}: {m['venue']} | {m['rawTitle']}: {m['before']} -> {m['after']}")


def judge_moves(path, cc, rows):
    """identity_measure's buckets for one moves-<cc>.jsonl: each move's baseline and head take, judged."""
    base, head = [], []
    with open(path, encoding="utf-8") as f:
        for line in f:
            if not line.strip():
                continue
            m = json.loads(line)
            for side, out in (("base", base), ("head", head)):
                out.append({"key": m["key"], "venue": m["venue"], "rawTitle": m["rawTitle"], "film": m[side]["film"],
                            "filmTitle": m[side]["filmTitle"], "basis": m[side]["basis"]})
    return measure.classify(cc, base, head, rows)


def harm_only(outcome):
    """Does switching the rule off fix wrong takes and cost no right one: the rule only ever does harm?"""
    return outcome["cure"] > 0 and all(outcome[b] == 0 for b in HARMFUL) and outcome["right->right"] == 0


# ── running ──────────────────────────────────────────────────────────────────────────────────────────────────────────

def recording_countries(pair):
    return sorted(d[len("enrichment-"):] for d in os.listdir(pair) if d.startswith("enrichment-"))


class Deadline(Exception):
    """The run's --deadline-minutes passed: stop where it stands; every configuration resolved so far is kept."""


def run_plan(repo, recording, pair, configs, out, lock, chunk, log, past_deadline=lambda: False):
    """Resolve `configs` over one recording, `chunk` configurations per sbt run (each run takes the lock anew)."""
    ccs = recording_countries(pair)
    chunks = _chunks(configs, ccs, chunk, lambda c, cc: _exists(os.path.join(out, c["id"], f"done-{cc}")),
                     _exists(os.path.join(out, "base")))
    for i, part in enumerate(chunks):
        if past_deadline():
            raise Deadline()
        wanted = sorted({cc for c in part for cc in reach(c, ccs)}) or ccs
        plan = _write_plan(out, i, part)
        command = (f"worker/IntegrationTest/runMain integration.IdentityRuleAblation --plan {plan} --out {out} "
                   f"--full {','.join(wanted)} --corpus-dir {pair}/corpus --fixtures {pair}")
        argv = gate(lock) + sbt_argv(repo, command)
        print(f"[ablation] {recording}: chunk {i + 1}/{len(chunks)}, {len(part)} configurations, countries {','.join(wanted)}", flush=True)
        status = relay(argv, repo, log, past_deadline=past_deadline)
        if status != 0:
            raise SystemExit(f"[ablation] {recording}: sbt run failed (exit {status}), log {log}")


def _exists(path: str) -> bool:
    return os.path.exists(path)


def _chunks(configs: List[Dict[str, Any]], ccs: List[str], chunk: int, done: Callable[[Dict[str, Any], str], bool],
            base_done: bool) -> List[List[Dict[str, Any]]]:
    """The configurations not yet resolved (`done` per country), `chunk` to a run; one empty run when nothing is left and
    no base was resolved."""
    todo = [c for c in configs if not all(done(c, cc) for cc in reach(c, ccs))]
    return [todo[i:i + chunk] for i in range(0, len(todo), chunk)] or ([] if base_done else [[]])


def _plan_json(part: List[Dict[str, Any]]) -> Dict[str, Any]:
    return {"configs": [{"id": c["id"], "rules": c["rules"], **({"countries": c["countries"]} if c["countries"] else {})}
                        for c in part]}


def _write_plan(out: str, i: int, part: List[Dict[str, Any]]) -> str:
    os.makedirs(out, exist_ok=True)
    plan = os.path.join(out, f"plan-{i}.json")
    with open(plan, "w", encoding="utf-8") as f:
        json.dump(_plan_json(part), f)
    return plan


PROGRESS = re.compile(r"^(?:\[(?:info|error)\] )?(\[ablation [^\]]*\] .*|\[[^\]]+\] FAILED: .*)$")


def relay(argv, cwd, log, now=lambda: datetime.now(timezone.utc).strftime("%H:%M:%SZ"), past_deadline=lambda: False):
    """Run `argv`, its whole output appended to `log` and its progress -- IdentityRuleAblation's `[ablation <cc>] ...`
    line per configuration and `[<cc>] FAILED: ...` -- printed as it comes, timed: a row cut off mid-run still shows in
    its job log how far it got (run 3559 timed out with every line of it in a log whose upload the timeout cancelled).
    Past the deadline (read at each line) it ends the run's process group and raises Deadline."""
    with open(log, "a", encoding="utf-8") as f, subprocess.Popen(argv, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                                                  text=True, errors="replace", start_new_session=True) as p:
        assert p.stdout is not None  # stdout=PIPE
        for line in p.stdout:
            f.write(line)
            m = PROGRESS.match(line.rstrip("\n"))
            if m:
                print(f"{now()} {m.group(1)}", flush=True)
            if past_deadline():
                end_group(p)
                raise Deadline()
        return p.wait()


def end_group(p: "subprocess.Popen[str]", grace: float = 30) -> None:
    """TERM the process group `p` leads, KILL it after `grace` seconds; return once every member is gone, not only `p`:
    the leader dying first left a member still running (Main #2583: the test's `sleep` alive after relay raised)."""
    if not send_to_group(p, signal.SIGTERM):
        return
    if not group_gone(p, grace) and send_to_group(p, signal.SIGKILL):
        group_gone(p, 5)


def send_to_group(p: "subprocess.Popen[str]", sig: int) -> bool:
    """Send `sig` to the group `p` leads (it made it: start_new_session, which Python 3.9 has and process_group= lacks); False when none is left to receive it. macOS
    answers EPERM, not ESRCH, for a group of only zombies (the leader exiting just before the kill, under load), so any
    OSError means the group is gone, as in tool_process.group_alive."""
    try:
        os.killpg(p.pid, sig)
    except OSError:
        return False
    return True


def group_gone(p: "subprocess.Popen[str]", seconds: float) -> bool:
    """Whether the process group `p` leads has no member left within `seconds` (`p` itself reaped)."""
    until = machine.monotonic() + seconds
    while True:
        p.poll()
        if not group_alive(p.pid):
            return True
        if machine.monotonic() > until:
            return False
        time.sleep(0.05)


def sbt_argv(repo, command):
    """The sbt run of `command`: against the MongoDB MONGODB_URI names when one is set (CI's), else in a mongod of its
    own (scripts/it-local.sh, the laptop's), niced either way."""
    if machine.environment().get("MONGODB_URI"):
        return ["nice", "-n", "10", "sbt", command]
    return ["nice", "-n", "10", os.path.join(repo, "scripts", "it-local.sh"), command]


def run_recordings(repo, recordings, configs, round_dir, lock, chunk, out, past_deadline=lambda: False):
    """run_plan over every recording, ONE AFTER ANOTHER: two sbt runs in one checkout collide on its server socket
    ("ServerAlreadyBootingException: Address already in use") and its compile output."""
    for rec, pair in recordings.items():
        run_plan(repo, rec, pair, configs, os.path.join(round_dir, rec), lock, chunk, os.path.join(out, f"sbt-{rec}.log"), past_deadline)


def gate(lock):
    """What an sbt run is wrapped in: an executable --lock is a slot runner (`<runner> <command...>`), any other path a
    lockf(1) file, none nothing."""
    if not lock:
        return []
    return [lock] if os.path.isfile(lock) and os.access(lock, os.X_OK) else ["lockf", "-t", "7200", lock]


def reach(config, ccs):
    return [cc for cc in ccs if not config.get("countries") or cc in config["countries"]]


def outcomes(configs, round_dir, recordings, rows):
    """{config id: outcome} summed over every recording and the countries each configuration reaches."""
    out = {c["id"]: empty_outcome() for c in configs}
    for rec, pair in recordings.items():
        ccs = recording_countries(pair)
        for c in configs:
            for cc in reach(c, ccs):
                path = os.path.join(round_dir, rec, c["id"], f"moves-{cc}.jsonl")
                if not os.path.exists(path):
                    raise SystemExit(f"[ablation] {path} missing: the run did not finish")
                add(out[c["id"]], f"{rec}/{cc}", judge_moves(path, cc, rows))
    return out


def determinism(round_dir, recordings):
    """Moves of the second baseline: any is noise the whole ablation would read as moves."""
    noisy = []
    for rec, pair in recordings.items():
        for cc in recording_countries(pair):
            path = os.path.join(round_dir, rec, "base-again", f"moves-{cc}.jsonl")
            if os.path.exists(path) and os.path.getsize(path) > 0:
                noisy.append(f"{rec}/{cc}")
    return noisy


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


def write_merged(out: str, paths: List[str]) -> Dict[str, Any]:
    """The shards' states merged into one, written with its report to `out`."""
    state: Dict[str, Any] = merge([json.load(open(path, encoding="utf-8")) for path in paths])
    os.makedirs(out, exist_ok=True)
    with open(os.path.join(out, "state.json"), "w", encoding="utf-8") as f:
        json.dump(state, f, indent=1)
    write_report(state, os.path.join(out, "report.md"))
    return state


def merge_shards(a: argparse.Namespace) -> int:
    """--merge: every shard's state.json under DIR in one state and report; nothing is run."""
    states = shard_states(Files.here(), a.merge)
    if not states:
        print(f"[ablation] no shard state.json under {a.merge}: no row uploaded its state", file=sys.stderr)
        return 1
    state = write_merged(a.out, states)
    print(f"[ablation] merged {len(states)} shards: {len(state['settled'])} rules settled, {len(state['pending'])} unsettled")
    return 0  # configurations left are a sweep's next dispatch (resume-run), not a failure: every `rounds`-bounded row leaves some


def baseline_fired(a: argparse.Namespace, r0: str, recordings: Dict[str, str]) -> Tuple[Counter[str], Dict[str, Any]]:
    """The rules the baselines fire, over every recording and country, and the title rules read last."""
    fired: Counter[str] = Counter()
    title_countries: Dict[str, Any] = {}
    for rec in recordings:
        title_countries = read_title_rules(os.path.join(r0, rec, "title-rules.tsv"))
        for cc in recording_countries(recordings[rec]):
            fired.update(read_fired(os.path.join(r0, rec, "base", f"fired-{cc}.tsv")))
    return fired, title_countries


def first_round(a: argparse.Namespace, repo: str, recordings: Dict[str, str], state: Dict[str, Any], save: Callable[[], None]) -> None:
    """Round 0: the baselines alone (their fired rules choose the batches; base-again proves the replay deterministic)."""
    r0 = os.path.join(a.out, "round-0")
    run_recordings(repo, recordings, [], r0, a.lock, a.chunk, a.out)
    noisy = determinism(r0, recordings)
    if noisy:
        raise SystemExit(f"[ablation] the baseline moved on a second resolve in {noisy}: the replay is not deterministic")
    fired, title_countries = baseline_fired(a, r0, recordings)
    rules = dict(title_countries) if "title" in a.kinds.split(",") else {}
    idfired = identity_rules(fired)
    rules.update({r: None for r in idfired if r.split(":", 1)[0] in a.kinds.split(",")})
    if a.only:
        rules = {r: rules.get(r) for r in a.only.split(",")}
    state["fired"] = {r: fired.get(r, 0) or idfired.get(r, 0) for r in rules}
    state["pending"] = shard_of(batches(rules, lambda r: rules[r], state["fired"], a.hot, a.cold), a.shard)
    state["round"] = 1
    save()


def main(argv: Optional[Sequence[str]] = None) -> int:
    a = parse_arguments(argv)
    started = machine.monotonic()
    if a.merge is not None:
        return merge_shards(a)
    repo = os.path.dirname(HERE)
    cache = machine.environment().get("KINOWO_IDENTITY_CACHE", os.path.expanduser("~/.cache/kinowo-identity"))
    recordings = {r: os.path.join(cache, "recordings", r, "pair", "test", "resources", "fixtures") for r in a.recordings.split(",")}
    rows = read_judgements(Files.here(), a.judgements or os.path.join(repo, "test", "resources", "fixtures", "identity-judgements.tsv"))
    os.makedirs(a.out, exist_ok=True)
    state_path = os.path.join(a.out, "state.json")
    state: Dict[str, Any] = json.load(open(state_path)) if os.path.exists(state_path) else {"round": 0, "settled": {}, "interactions": [], "pending": None}
    save = functools.partial(atomic.write_json, state_path, state, indent=1)
    if state["pending"] is None:  # a resumed state has chosen its batches already, and every later round resolves its own baseline
        first_round(a, repo, recordings, state, save)
    # read from round 1 only: a round-0 cut would leave baselines (fired-<cc>.tsv) a resumed run does not carry
    past_deadline = (lambda: machine.monotonic() - started > a.deadline_minutes * 60) if a.deadline_minutes else (lambda: False)
    try:
        resolve_rounds(a, repo, recordings, rows, state, save, past_deadline)
    except Deadline:
        save()
        write_report(state, os.path.join(a.out, "report.md"))
        print(f"::notice::[ablation] stopped at the {a.deadline_minutes:g}-minute deadline in round {state['round']} "
              f"({len(state['pending'] or [])} configurations); a run with resume-run naming this one carries on from its last "
              f"resolved configuration", flush=True)
        return 0
    write_report(state, os.path.join(a.out, "report.md"))
    left = f", {len(state['pending'])} configurations left for a resumed run" if state["pending"] else ""
    print(f"[ablation] done: {len(state['settled'])} rules settled{left}, report {os.path.join(a.out, 'report.md')}")
    return 0


def resolve_rounds(a: argparse.Namespace, repo: str, recordings: Dict[str, str], rows: List[Any], state: Dict[str, Any],
                   save: Callable[[], None], past_deadline: Callable[[], bool]) -> None:
    """Resolve the pending rounds, up to --max-rounds, saving the state after each."""
    rounds = 0
    while state["pending"] and (not a.max_rounds or rounds < a.max_rounds):
        rounds += 1
        configs = state["pending"]
        rd = os.path.join(a.out, f"round-{state['round']}")
        print(f"[ablation] round {state['round']}: {len(configs)} configurations, {sum(len(c['rules']) for c in configs)} rules", flush=True)
        run_recordings(repo, recordings, configs, rd, a.lock, a.chunk, a.out, past_deadline)
        noisy = determinism(rd, recordings)
        if noisy:
            raise SystemExit(f"[ablation] round {state['round']}: the baseline moved on a second resolve in {noisy}")
        results = outcomes(configs, rd, recordings, rows)
        nxt, settled, interactions = next_round(results, configs)
        state["settled"].update(settled)
        state["interactions"] += [{"rules": rs, "outcome": o} for rs, o in interactions]
        state["pending"] = nxt
        state["round"] += 1
        save()


REPORT_COLUMNS = ["moved", "cure", "gained-right", "right-lost", "right->wrong", "new-wrong", "to-right", "unjudged", "gained-unjudged"]


def write_report(state: Dict[str, Any], path: str) -> None:
    settled = state["settled"]
    movers = sorted((r for r, o in settled.items() if total(o)), key=lambda r: -settled[r]["moved"])
    zero = sorted(set(settled) - set(movers))
    harm = [r for r in movers if harm_only(settled[r])]
    lines = [f"rules settled: {len(settled)}; move takes: {len(movers)}; move none: {len(zero)}; only harm: {len(harm)}", "",
             "| rule | fired | " + " | ".join(REPORT_COLUMNS) + " |", "|" + "---|" * (len(REPORT_COLUMNS) + 2)]
    lines += _report_rows(settled, state.get("fired", {}), movers)
    lines += _report_sections(state, harm, zero)
    with open(path, "w", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n")


def _report_rows(settled: Dict[str, Any], fired: Dict[str, int], movers: List[str]) -> List[str]:
    return [f"| `{r}` | {fired.get(r, 0)} | " + " | ".join(str(settled[r][c]) for c in REPORT_COLUMNS) + " |" for r in movers]


def _report_sections(state: Dict[str, Any], harm: List[str], zero: List[str]) -> List[str]:
    settled, fired = state["settled"], state.get("fired", {})
    return (["", "## Only harm", ""] + [f"- `{r}`: " + "; ".join(settled[r]["examples"][:3]) for r in harm]
            + ["", "## Interactions", ""] + [f"- {', '.join('`' + r + '`' for r in i['rules'])}: moved {i['outcome']['moved']}"
                                             for i in state["interactions"]]
            + ["", "## Move nothing", ""] + [f"- `{r}` (fired {fired.get(r, 0)})" for r in zero])


if __name__ == "__main__":
    sys.exit(main())
