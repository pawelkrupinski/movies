#!/usr/bin/env python3
"""Log-derived gauges: how often the fleet's logs say a thing is wrong, published as metrics for rules/log-rates.rules.

WHY THIS EXISTS. A 14-day triage (2026-12-07) found two failures by reading VictoriaLogs that nothing alerted on: worker-uk
logged 15,763 WARNs on 12-02 (every failure in the workers logs at WARN, never ERROR, so no error-rate rule can see it)
and Caddy answered 502 to registry.kinowo.net (the image registry the cluster pulls from). An alert is missing wherever a
failure was found by reading logs: this turns the two log shapes into gauges, the way identity-regressions.py does for the
take-change log.

WHAT IT READS, every run, over the last WINDOW (VictoriaLogs' own `stats`, one query each):
  kinowo_log_warn_lines{app}      lines of level WARN per app (worker-uk, web-pl, ...), a 0 for an app that logged and did
                                  not warn, so a quiet app is a value and a missing one is a fault
  kinowo_log_caddy_502_lines{vhost}  Caddy lines of status 502 (its upstream refused or timed out) per request host; the
                                  registry's vhost is always written, 0 when it has none
  kinowo_log_rates_last_success_timestamp_seconds   when both were last read

ON FAILURE THE FILE IS LEFT AS IT WAS and its timestamp ages: LogRatesWatchStale fires at 30 minutes. Rewriting it empty would
resolve every firing alert on a VictoriaLogs hiccup.

Usage:
  log-rates.py publish --url http://10.20.0.11:9428 --out /etc/node-exporter/textfile.d/log-rates.prom
"""

import argparse
import datetime
import json
import os
import tempfile
import urllib.parse
import urllib.request
from typing import Callable, Dict, Iterable, List

WINDOW = "15m"
REGISTRY_VHOST = "registry.kinowo.net"

WARN_QUERY = (f'_time:{WINDOW} app:~"worker-.*|web-.*" | stats by (app) count() if (level:WARN) as warns')
CADDY_502_QUERY = (f'_time:{WINDOW} SYSLOG_IDENTIFIER:=caddy "\\"status\\":502" '
                   '| extract "\\"host\\":\\"<vhost>\\"" | stats by (vhost) count() as lines')

Fetch = Callable[[str], Iterable[str]]


def _escape(value: str) -> str:
    return value.replace("\\", "\\\\").replace("\n", "\\n").replace('"', '\\"')


def counts(lines: Iterable[str], key: str, field: str) -> Dict[str, int]:
    """`stats by (key)` answer lines -> {key value: integer field}; a row with no key value (a line with no such field) is dropped."""
    out: Dict[str, int] = {}
    for line in lines:
        if not line.strip():
            continue
        row = json.loads(line)
        if row.get(key):
            out[row[key]] = int(row[field])
    return out


def render(warns: Dict[str, int], caddy_502: Dict[str, int], now: float) -> str:
    """The textfile, `# TYPE` headers and all."""
    out: List[str] = []
    out.append(f"# HELP kinowo_log_warn_lines Lines of level WARN an app logged in the last {WINDOW} (the workers log failures at WARN, never ERROR).")
    out.append("# TYPE kinowo_log_warn_lines gauge")
    for app, n in sorted(warns.items()):
        out.append(f'kinowo_log_warn_lines{{app="{_escape(app)}"}} {n}')
    out.append(f"# HELP kinowo_log_caddy_502_lines Caddy lines of status 502 in the last {WINDOW}, by request host (its upstream refused or timed out).")
    out.append("# TYPE kinowo_log_caddy_502_lines gauge")
    for vhost, n in sorted({REGISTRY_VHOST: 0, **caddy_502}.items()):
        out.append(f'kinowo_log_caddy_502_lines{{vhost="{_escape(vhost)}"}} {n}')
    out.append("# HELP kinowo_log_rates_last_success_timestamp_seconds When the logs were last read and published.")
    out.append("# TYPE kinowo_log_rates_last_success_timestamp_seconds gauge")
    out.append(f"kinowo_log_rates_last_success_timestamp_seconds {int(now)}")
    return "\n".join(out) + "\n"


def publish(fetch: Fetch, now: float) -> str:
    """Read both answers (an exception leaves the previous file in place) and render them."""
    return render(counts(fetch(WARN_QUERY), "app", "warns"), counts(fetch(CADDY_502_QUERY), "vhost", "lines"), now)


def victoria_logs(url: str) -> Fetch:
    """The adapter: a LogsQL query against VictoriaLogs, answered as JSON lines."""
    def fetch(query: str) -> Iterable[str]:
        data = urllib.parse.urlencode({"query": query}).encode()
        with urllib.request.urlopen(url.rstrip("/") + "/select/logsql/query", data=data, timeout=120) as resp:
            return resp.read().decode("utf-8").splitlines()
    return fetch


def write_atomically(path: str, text: str) -> None:
    """node_exporter must never read half a file (a torn line fails the whole file's parse)."""
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), prefix=".log-rates.")
    with os.fdopen(fd, "w") as f:
        f.write(text)
    os.chmod(tmp, 0o644)
    os.replace(tmp, path)


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: List[str] = None) -> None:  # type: ignore[assignment]
    p = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    sub = p.add_subparsers(dest="cmd", required=True)
    pp = sub.add_parser("publish")
    pp.add_argument("--url", required=True)
    pp.add_argument("--out", required=True)
    args = p.parse_args(argv)
    now = datetime.datetime.now(datetime.timezone.utc).timestamp()
    write_atomically(args.out, publish(victoria_logs(args.url), now))


if __name__ == "__main__":
    main()
