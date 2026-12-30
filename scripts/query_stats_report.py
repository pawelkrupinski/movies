#!/usr/bin/env python3
# Purpose: Rank the query shapes a MongoDB 9.0 server has seen ($queryStats) by total time, count or scan waste; read-only
"""RANK THE QUERY SHAPES A MONGODB 9.0 SERVER HAS SEEN, from its `$queryStats` (9.0 samples 1% of operations by default).

    query_stats_report.py --input FILE [--by total|count|scan] [--top N]    a recorded `$queryStats` result (JSON array)
    query_stats_report.py --uri MONGODB_URI [...]                           the same, read from that server by mongosh

It reads and prints; it never writes to the server. It is given no URI of its own: the caller names the server (the local
mirror runs 8.3 and has no `$queryStats`; prod mongo-1 runs 9.0 -- run it there through `scripts/with-prod-mongo.sh`, the
owner's step). Each shape is one row: namespace, command, executions, total / mean / max time, documents examined per
document returned (the scan waste: ~1 is an indexed read, thousands is a scan), and the shape itself (values are `?type`
placeholders already). `--by count` finds the N+1 candidates the `loop-query` heuristic only guesses at; `--by scan`
finds the full scans.
"""
from __future__ import annotations

import argparse
import json
import os
import sys
from dataclasses import dataclass
from typing import Callable, List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

MONGOSH_AT = os.path.join(HERE, "local-mirror", "mongosh-at.sh")
PIPELINE = "print(JSON.stringify(EJSON.serialize(db.getSiblingDB('admin').aggregate([{$queryStats:{}}]).toArray())))"
SHAPE_WIDTH = 160


@dataclass(frozen=True)
class Shape:
    namespace: str
    command: str
    executions: int
    total_micros: int
    max_micros: int
    docs_examined: int
    docs_returned: int
    text: str

    @property
    def mean_micros(self) -> float:
        return self.total_micros / self.executions if self.executions else 0.0

    @property
    def scan_ratio(self) -> float:
        """Documents examined per document returned (a read returning nothing counts each examined one)."""
        return self.docs_examined / max(self.docs_returned, 1)


def total_of(stat: Mapping[str, object], name: str) -> int:
    part = stat.get(name)
    total = part.get("sum") if isinstance(part, dict) else None
    return int(total) if isinstance(total, (int, float)) else 0


def namespace_of(shape: Mapping[str, object]) -> str:
    ns = shape.get("cmdNs")
    return f"{ns.get('db', '?')}.{ns.get('coll', '')}" if isinstance(ns, dict) else "?"


def shape_of(entry: Mapping[str, object]) -> Optional[Shape]:
    """One `$queryStats` document as a Shape; None for a document that holds no query shape (never raised on)."""
    key, metrics = entry.get("key"), entry.get("metrics")
    query_shape = key.get("queryShape") if isinstance(key, dict) else None
    if not isinstance(query_shape, dict) or not isinstance(metrics, dict):
        return None
    body = {k: v for k, v in query_shape.items() if k not in ("cmdNs", "command")}
    exec_stat, examined = metrics.get("totalExecMicros"), metrics.get("queryExec")
    queried = examined if isinstance(examined, dict) else {}
    return Shape(
        namespace=namespace_of(query_shape), command=str(query_shape.get("command", "?")),
        executions=int(metrics.get("execCount", 0)),
        total_micros=total_of(metrics, "totalExecMicros"),
        max_micros=int(exec_stat.get("max", 0)) if isinstance(exec_stat, dict) else 0,
        docs_examined=total_of(queried, "docsExamined"), docs_returned=total_of(queried, "docsReturned"),
        text=json.dumps(body, separators=(",", ":"), sort_keys=True))


def shapes_in(text: str) -> List[Shape]:
    """Every shape of a `$queryStats` result printed as JSON (an array of documents, EJSON relaxed or canonical)."""
    parsed = json.loads(text)
    entries = parsed if isinstance(parsed, list) else []
    return [s for s in (shape_of(e) for e in entries if isinstance(e, dict)) if s is not None]


ORDERS: Mapping[str, Callable[[Shape], float]] = {
    "total": lambda s: float(s.total_micros),
    "count": lambda s: float(s.executions),
    "scan": lambda s: s.scan_ratio,
}


def ranked(shapes: Sequence[Shape], by: str, top: int) -> List[Shape]:
    return sorted(shapes, key=ORDERS[by], reverse=True)[:top]


def row(shape: Shape) -> str:
    text = shape.text if len(shape.text) <= SHAPE_WIDTH else shape.text[:SHAPE_WIDTH - 1] + "…"
    return (f"{shape.namespace}\t{shape.command}\t{shape.executions}\t{shape.total_micros / 1000:.1f}\t"
            f"{shape.mean_micros / 1000:.2f}\t{shape.max_micros / 1000:.1f}\t{shape.scan_ratio:.1f}\t{text}")


HEADER = "namespace\tcommand\texecutions\ttotal_ms\tmean_ms\tmax_ms\tscanned_per_returned\tshape"


def report(shapes: Sequence[Shape], by: str, top: int) -> str:
    return "\n".join([HEADER, *(row(s) for s in ranked(shapes, by, top))])


def read_from_server(runner: tool_process.Runner, env: Mapping[str, str], uri: str) -> str:
    """The server's `$queryStats` as JSON; the URI travels to mongosh-at.sh, never printed."""
    done = runner.capture(tool_process.Command([MONGOSH_AT, uri, "--quiet", "--eval", PIPELINE], env))
    if done.code != 0:
        raise SystemExit(f"[query-stats-report] mongosh failed: {done.stderr.strip() or done.stdout.strip()}")
    return done.stdout.strip().splitlines()[-1]


def main(argv: Sequence[str], files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0] if __doc__ else None)
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--input", help="a recorded $queryStats result (JSON array)")
    source.add_argument("--uri", help="the 9.0 server to read it from (mongosh)")
    parser.add_argument("--by", choices=sorted(ORDERS), default="total")
    parser.add_argument("--top", type=int, default=20)
    args = parser.parse_args(argv)
    text = files.read_text(args.input) if args.input else read_from_server(runner, env, args.uri)
    print(report(shapes_in(text), args.by, args.top))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here(), tool_process.SubprocessRunner(), machine.environment()))
