"""THE VALUES of scripts/identity_measure_cli_footprint.py: which trace asset serves a country, the key of the base's
identity code, what the normalizer-trace check's answer says and means, and the files of a proved footprint. No IO here."""
from __future__ import annotations

import enum
import hashlib
import re
from dataclasses import dataclass
from typing import Dict, List, Optional, Tuple


class Readings(enum.Enum):
    """What the normalizer-trace check said of a country's title readings."""
    ALIKE = "every reading reads alike"
    OTHERWISE = "a reading reads otherwise, or cannot be made again"
    UNCHECKED = "the readings could not be checked"


class Channel(enum.Enum):
    SAY = "a line of the tool's own voice"
    STDERR = "text written to stderr as it is"


@dataclass(frozen=True)
class Emission:
    channel: Channel
    text: str


@dataclass(frozen=True)
class CheckReport:
    readings: Readings
    emissions: Tuple[Emission, ...]


def find_trace_asset(names: str, cc: str, code: str, recording: str) -> Optional[Tuple[str, str]]:
    """(asset, size) of the newest listed trace of a country at the base's code over the recording (or the pinned
    pair); `names` is the release's `<name> <size>` lines, newest first."""
    side = f"n{recording}" if recording else "p[0-9]+"
    found = re.search(rf"(?m)^(takes-trace-{cc}-{code}-{side}\.gz) (\S*)", names)
    return (found.group(1), found.group(2)) if found else None


def missing_trace_message(cc: str, code: str, base: str, recording: str) -> str:
    over = f"recording {recording}" if recording else "the pinned pair"
    return f"footprint: no trace of {cc} at the base's identity code ({code}, {base[:9]}) over {over} -- the full measure"


def cached_trace_name(asset: str, size: str) -> str:
    """Kept by name and size: the newest trace of a code over a recording replaces an older one of the name."""
    return f"{asset[:-3]}.{size}.jsonl.gz"


def tree_key(listing: Optional[str]) -> Optional[str]:
    return hashlib.sha256(listing.encode()).hexdigest()[:24] if listing is not None else None


def check_report(cc: str, rc: int, text: str, differ_text: str, differ: str) -> CheckReport:
    """What to say of the check's exit code `rc`, its log `text` and the differing readings: the first lines of them
    only; UNCHECKED when it could not run."""
    said = [line for line in text.splitlines() if line.startswith("[normalizer-trace]")]
    out = [Emission(Channel.SAY, f"footprint: {cc}: {said[-1][len('[normalizer-trace] '):] if said else ''}")]
    if rc == 1:
        out.append(Emission(Channel.SAY, f"footprint: {cc} reads titles otherwise -- takes may move (the first of them: "
                                         "country, method, arguments, base, head):"))
        out.append(Emission(Channel.STDERR, "".join(f"    {line}" for line in differ_text.splitlines(keepends=True)[:20])))
    elif rc == 3:
        out.append(Emission(Channel.SAY, f"footprint: {cc}: some readings cannot be made again (above; {differ}) -- no "
                                         "proof either way"))
    elif rc != 0:
        out.append(Emission(Channel.STDERR, text))
        out.append(Emission(Channel.SAY, f"footprint: {cc}'s readings could not be checked -- the full measure"))
        return CheckReport(Readings.UNCHECKED, tuple(out))
    return CheckReport(Readings.OTHERWISE if rc != 0 else Readings.ALIKE, tuple(out))


def unmoved_files(base: str, countries: List[str]) -> Dict[str, str]:
    """The artifacts of a footprint that proved no take can move, by path under the output directory."""
    files: Dict[str, str] = {}
    for cc in countries:
        files[f"identity-takes-{cc}/base.txt"] = base + "\n"
        files[f"identity-takes-{cc}/verdict.txt"] = (
            f"identity takes ({cc}): footprint -- every one of the base's title readings reads alike under the head's "
            "rules: no take can have moved\n")
    return files


def unmoved_rows(countries: List[str]) -> Dict[str, str]:
    return {cc: "footprint" for cc in countries}
