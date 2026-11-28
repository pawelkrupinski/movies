"""The take-change lines of scripts/listing-history: a production `identity take change:` log line (VictoriaLogs JSON, or
the message text of lines before 2026-10-14) read into a Change, and the LogsQL that finds a listing's lines."""
from __future__ import annotations

import datetime
import json
import re
from dataclasses import dataclass
from typing import Any, Dict, Optional

Line = Dict[str, Any]


def timestamp_of(iso: str) -> float:
    text = iso.replace("Z", "")
    if "." in text:
        head, frac = text.split(".", 1)
        text = f"{head}.{frac[:6]}"
    return datetime.datetime.fromisoformat(text).replace(tzinfo=datetime.timezone.utc).timestamp()



# Take-change lines

@dataclass
class Change:
    time: float
    kind: str
    venue: str
    listing: str
    before: str
    after: str
    basis: str
    build: str = ""
    title_after: str = ""
    confidence: str = ""
    projection: str = ""
    mode: str = ""
    pod: str = ""
    reason: str = ""

    @property
    def key(self) -> str:
        return f"{self.venue} | {self.listing}"


TEXT = re.compile(r"identity take change: (lost|changed|gained) (.+?) \| (.+?): (none|tmdb \d+)(?: \((.*?)\))? -> "
                  r"(none|tmdb \d+)(?: \((.*?)\))?(?: \(([0-9a-f]+)\))?; reason (\w+)(?:: (.*))?$")


def parse_change(line: Line) -> Optional[Change]:
    """A take-change log line (VictoriaLogs JSON): its fields when it has them, else its message (lines before 10-14)."""
    when = timestamp_of(line["_time"])
    if line.get("kind") and line.get("venue"):
        return Change(when, line["kind"], line["venue"], line.get("listing", ""), _tmdb(line, "before"), _tmdb(line, "after"),
                      line.get("basis", ""), line.get("build", ""), _first(line, "title_after"), _first(line, "confidence"),
                      _first(line, "projection_id"), _first(line, "projection_mode"), _first(line, "pod"),
                      _first(line, "reason_first", "reason_last"))
    match = TEXT.search(line.get("_msg", ""))
    if not match:
        return None
    kind, venue, listing, before, _, after, title_after, _, basis, reason = match.groups()
    return Change(when, kind, venue, listing, before, after, basis, title_after=title_after or "", reason=reason or "",
                  pod=_first(line, "pod"))


def _tmdb(line: Line, side: str) -> str:
    return f"tmdb {line[f'tmdb_{side}']}" if line.get(f"tmdb_{side}") else "none"


def _first(line: Line, *keys: str) -> str:
    """The first of the line's `keys` that holds something, else the empty string."""
    return next((line[k] for k in keys if line.get(k)), "")


def re2_escape(text: str) -> str:
    """A literal for Go's RE2 (VictoriaLogs, and Mongo's PCRE alike): its metacharacters escaped, nothing else —
    RE2 refuses an escaped space or letter, which Python's re.escape writes."""
    return re.sub(r"([\\.+*?()|\[\]{}^$])", r"\\\1", text)


def logsql(cc: str, venue: str, title: str, since: str) -> str:
    """Take-change lines of the country whose message names a venue and a listing holding the two substrings. A regex
    over the message, so the older text-only lines are found too; the caller keeps only the exact matches."""
    pattern = f"(?i)identity take change: (lost|changed|gained) [^|]*{re2_escape(venue)}[^|]* \\| .*{re2_escape(title)}"
    return (f'_time:{since} "identity take change" country:{cc} _msg:~{json.dumps(pattern, ensure_ascii=False)} | sort by (_time)')
