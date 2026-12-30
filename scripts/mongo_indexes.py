#!/usr/bin/env python3
"""List prod Mongo's indexes with their usage and flag undeclared ones; hide, unhide or drop an unused one

  scripts/mongo-indexes
      read-only: per database, every index with its $indexStats ops and since-when (the stats began then: mongod's
      start), `hidden` where it is, and UNDECLARED where no code declares it (test/resources/declared-mongo-indexes.tsv)
  scripts/mongo-indexes --hide NAME...     collMod hidden:true: the planner stops using it, it is still maintained
  scripts/mongo-indexes --unhide NAME...   collMod hidden:false: undoes a hide
  scripts/mongo-indexes --drop NAME...     dropIndexes: refused unless the index is already hidden
NAME is `collection.index` (e.g. `cinema_scrapes.scrapedAt_1`) and covers every database holding it. Every NAME is
decided before anything is applied; one refusal applies nothing (exit 1, each reason on stderr). Refused, for --hide and
--drop: an index code still declares; a server up under 7 days; an index with any op since the stats began; `_id_`, a
TTL index and a unique one; a name no database holds. A hidden index waits its hide period: `--drop` of one not hidden
is refused. Declared list: held equal to the code by scripts/mongo_indexes_test.py.

One Touch ID, one tunnel: the tool runs itself again under scripts/with-prod-mongo.sh --both (the harness of
scripts/prod-ops.sh); everything runs as root (MONGO_ROOT_URI). Tests: scripts/mongo_indexes_test.py."""
from __future__ import annotations

import json
import os
import sys
from typing import Callable, Dict, FrozenSet, List, Mapping, NamedTuple, NoReturn, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from mongo import prod_ops_session  # noqa: E402

TOOL = "mongo-indexes"
WITH_PROD_MONGO = os.path.join(HERE, "with-prod-mongo.sh")
DECLARED_FILE = os.path.join(HERE, "..", "test", "resources", "declared-mongo-indexes.tsv")
MIN_UPTIME_SECONDS = 7 * 24 * 3600
ACTIONS = ("--hide", "--unhide", "--drop")

READ_JS = """
  const found = [];
  const uptime = db.adminCommand({ serverStatus: 1 }).uptime;
  db.adminCommand({ listDatabases: 1, nameOnly: true }).databases.map(d => d.name)
    .filter(n => /^kinowo/.test(n) && !/_mirror$|_prod_mirror$|_local$/.test(n)).forEach(name => {
    const database = db.getSiblingDB(name);
    database.getCollectionInfos({ type: "collection" }).forEach(info => {
      const stats = {};
      database.getCollection(info.name).aggregate([{ $indexStats: {} }]).forEach(s => { stats[s.name] = s.accesses; });
      database.getCollection(info.name).getIndexes().forEach(ix => {
        const a = stats[ix.name] || { ops: 0, since: null };
        found.push({ db: name, collection: info.name, name: ix.name, unique: ix.unique === true,
                     ttl: ix.expireAfterSeconds !== undefined, hidden: ix.hidden === true,
                     ops: Number(a.ops), since: a.since ? a.since.toISOString() : "" });
      });
    });
  });
  print(JSON.stringify({ uptime: Number(uptime), indexes: found }));"""


class Index(NamedTuple):
    db: str
    collection: str
    name: str
    unique: bool
    ttl: bool
    hidden: bool
    ops: int
    since: str

    @property
    def ref(self) -> str:
        return f"{self.collection}.{self.name}"


class Reading(NamedTuple):
    uptime_seconds: int
    indexes: Tuple[Index, ...]


class Request(NamedTuple):
    action: str
    names: Tuple[str, ...]


class Step(NamedTuple):
    """One index change in one database: `action` is --hide, --unhide or --drop."""
    action: str
    db: str
    collection: str
    name: str


class Decision(NamedTuple):
    refusals: Tuple[str, ...]
    steps: Tuple[Step, ...]


def parse_reading(text: str) -> Reading:
    raw = json.loads(text)
    return Reading(int(raw["uptime"]), tuple(
        Index(i["db"], i["collection"], i["name"], i["unique"], i["ttl"], i["hidden"], i["ops"], i["since"])
        for i in raw["indexes"]))


def parse_declared(text: str) -> FrozenSet[Tuple[str, str]]:
    """(collection, index name) of each row of the declared list; `#` lines and blanks are comments."""
    rows = [line.split("\t") for line in text.splitlines() if line.strip() and not line.startswith("#")]
    return frozenset((r[0], r[1]) for r in rows)


def is_declared(index: Index, declared: FrozenSet[Tuple[str, str]]) -> bool:
    return (index.collection, index.name) in declared


def refusals_for(index: Index, action: str, uptime_seconds: int, declared: FrozenSet[Tuple[str, str]]) -> List[str]:
    """Why `action` (--hide or --drop) is refused on `index`: every reason, none when it may go ahead."""
    reasons = []
    if index.name == "_id_":
        reasons.append("_id_ is never touched")
    if index.ttl:
        reasons.append("a TTL index expires rows")
    if index.unique:
        reasons.append("a unique index is a constraint")
    if is_declared(index, declared):
        reasons.append("code still declares it")
    if uptime_seconds < MIN_UPTIME_SECONDS:
        reasons.append(f"the server is up {uptime_seconds // 3600} h, under 7 days: its stats prove nothing yet")
    if index.ops > 0:
        reasons.append(f"it has {index.ops} ops since {index.since}")
    if action == "--drop" and not index.hidden:
        reasons.append("it is not hidden yet: hide it first and wait")
    return reasons


def changes_state(index: Index, action: str) -> bool:
    """Whether `action` does anything: hiding a hidden index and unhiding a visible one are no-ops."""
    return index.hidden != (action == "--hide") if action != "--drop" else True


def decide_name(reading: Reading, action: str, name: str, declared: FrozenSet[Tuple[str, str]]) -> Decision:
    held = [i for i in reading.indexes if i.ref == name]
    if not held:
        return Decision((f"{name}: no database holds it",), ())
    refusals: List[str] = []
    steps: List[Step] = []
    for index in held:
        reasons = [] if action == "--unhide" else refusals_for(index, action, reading.uptime_seconds, declared)
        refusals.extend(f"{index.db}.{name}: {reason}" for reason in reasons)
        if not reasons and changes_state(index, action):
            steps.append(Step(action, index.db, index.collection, index.name))
    return Decision(tuple(refusals), tuple(steps))


def decide(reading: Reading, request: Request, declared: FrozenSet[Tuple[str, str]]) -> Decision:
    """Every name decided before anything is applied: one refusal anywhere and no step is returned."""
    decisions = [decide_name(reading, request.action, name, declared) for name in request.names]
    refusals = tuple(r for d in decisions for r in d.refusals)
    return Decision(refusals, () if refusals else tuple(s for d in decisions for s in d.steps))


def parse_arguments(argv: Sequence[str]) -> Optional[Request]:
    """None for the read-only listing; a Request for an action with at least one NAME; ValueError otherwise."""
    if not argv:
        return None
    if argv[0] not in ACTIONS or len(argv) < 2 or any(a.startswith("-") or "." not in a for a in argv[1:]):
        raise ValueError(__doc__)
    return Request(argv[0], tuple(argv[1:]))


def listing(reading: Reading, declared: FrozenSet[Tuple[str, str]]) -> List[str]:
    lines = [f"server up {reading.uptime_seconds // 3600} h ({reading.uptime_seconds / 86400:.1f} days)"]
    by_db: Dict[str, List[Index]] = {}
    for index in reading.indexes:
        by_db.setdefault(index.db, []).append(index)
    undeclared: Set[str] = set()
    for db_name in sorted(by_db):
        indexes = sorted(by_db[db_name], key=lambda i: (i.collection, i.name))
        lines.append(f"== {db_name}: {len(indexes)} indexes")
        for i in indexes:
            flags = [f for f, on in (("hidden", i.hidden), ("unique", i.unique), ("ttl", i.ttl)) if on]
            if i.name != "_id_" and not is_declared(i, declared):
                flags.append("UNDECLARED")
                undeclared.add(i.ref)
            lines.append(f"  {i.collection}.{i.name}\tops {i.ops}\tsince {i.since}\t{' '.join(flags)}".rstrip())
    lines.append(f"summary: {len(reading.indexes)} indexes in {len(by_db)} databases; "
                 f"{len(undeclared)} undeclared names: {', '.join(sorted(undeclared)) or 'none'}")
    return lines


def apply_js(step: Step) -> str:
    target = f"db.getSiblingDB({json.dumps(step.db)})"
    if step.action == "--drop":
        return f"print(JSON.stringify({target}.getCollection({json.dumps(step.collection)}).dropIndex({json.dumps(step.name)})))"
    hidden = "true" if step.action == "--hide" else "false"
    return (f"print(JSON.stringify({target}.runCommand({{ collMod: {json.dumps(step.collection)}, "
            f"index: {{ name: {json.dumps(step.name)}, hidden: {hidden} }} }})))")


class IndexesTool:
    def __init__(self, mongosh: prod_ops_session.Mongosh, declared: FrozenSet[Tuple[str, str]]) -> None:
        self.mongosh, self.declared = mongosh, declared

    def run(self, request: Optional[Request]) -> int:
        reading = parse_reading(self.mongosh.as_root(READ_JS))
        if request is None:
            print("\n".join(listing(reading, self.declared)))
            return 0
        decision = decide(reading, request, self.declared)
        if decision.refusals:
            for reason in decision.refusals:
                print(f"[{TOOL}] REFUSED: {reason}", file=sys.stderr)
            return 1
        for step in decision.steps:
            print(f"{step.action} {step.db}.{step.collection}.{step.name}: {self.mongosh.as_root(apply_js(step))}", flush=True)
        if not decision.steps:
            print("nothing to change")
        return 0


def read_declared(path: str) -> FrozenSet[Tuple[str, str]]:
    with open(path, encoding="utf-8") as handle:
        return parse_declared(handle.read())


def main(argv: List[str], env: Mapping[str, str], replace: Callable[[Sequence[str]], NoReturn]) -> int:
    request: Optional[Request] = None
    problem: Optional[str] = None
    try:
        request = parse_arguments(argv)
    except ValueError as bad:
        problem = str(bad)
    ended = prod_ops_session.start(__doc__, argv, problem, env, replace, WITH_PROD_MONGO, os.path.abspath(__file__))
    if ended is not None:
        return ended
    return IndexesTool(prod_ops_session.Mongosh.real(env), read_declared(DECLARED_FILE)).run(request)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), machine.replace))
