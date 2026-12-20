"""Which types the coupling measure calls DATA and which COLLABORATORS, as the ratchet holds them (coupling_ratchet.py,
its module docstring, THE CLASSIFICATION): the checked-in verdicts (test/resources/coupling-collaborators.tsv, one
`<type><TAB>data|collaborator` row a top-level type), the verdicts measured (couplingReport's collaborators, folded
from its named types to their top-level types), and the flips between them. A type moving INTO the data bucket drops out
of every fan-out and abstractness count, so it is a loosening that needs its `Coupling: <why>` trailer. Any other
way the file lags the measure (a type new, gone, or turned collaborator) is refused until `--update` records it, no
trailer: the file never lags, so an update writes only the rows its own change moved."""
from __future__ import annotations

import functools
from typing import Callable, Dict, List, Mapping, Optional, Sequence, Set, Tuple

import ci_machine
from coupling_growth import rises_recorded
from coupling_rows import Fanouts, read_fanouts, update
from trailers import text_at as file_at
from ratchets import baseline_ratchet  # on the path since coupling_rows imported trailers

VERDICTS_PATH = "test/resources/coupling-collaborators.tsv"
RiseRefused = Callable[[str, str, str, List[str], Callable[[str, str], List[str]]], bool]  # the ratchet's `rise_refused(rng, path, header, rises, rose)`
DATA, COLLABORATOR = "data", "collaborator"
HEADER = ("# THE CLASSIFICATION (scripts/coupling-report --update writes it; scripts/ci/coupling_ratchet.py holds every push to it):\n"
          "# each top-level production type, `data` (no coupling: it counts in no fan-out or abstractness) or `collaborator`.\n"
          "# A type that was a collaborator and is data now lands only in a commit carrying `Coupling: <why it is data>`.\n"
          "# The file is the measured classification, never behind it: a type new, gone or turned collaborator is recorded in\n"
          "# the push making it (no trailer), so an --update writes only the rows its own change moved.\n")

Verdicts = Dict[str, str]


def parse_verdicts(text: str) -> Verdicts:
    """The verdict rows of the checked-in file (`#` lines and blank lines are comments)."""
    out: Verdicts = {}
    for line in text.splitlines():
        cols = line.split("\t")
        if len(cols) == 2 and not line.startswith("#") and cols[1] in (DATA, COLLABORATOR):
            out[cols[0]] = cols[1]
    return out


def top_level(unit: str, types: Dict[str, bool]) -> str:
    """The top-level type a named type (`pkg.Outer.Inner`, an object's `pkg.Outer$`) belongs to: its name, less a
    trailing `$`, cut at the last `.` until it is one of `types`; the name itself when none is."""
    name = unit.rstrip("$")
    while name not in types and "." in name:
        name = name.rsplit(".", 1)[0]
    return name if name in types else unit.rstrip("$")


def measured_verdicts(collaborators_text: str, types: List[str]) -> Verdicts:
    """Each top-level production type's verdict from couplingReport's collaborators (`<named type><TAB>data|collaborator
    [<TAB>why]` a line) and fanouts (`types`: every top-level type): a collaborator when any of its named types is."""
    known = {t: False for t in types}
    for line in collaborators_text.splitlines():
        cols = line.split("\t")
        if len(cols) >= 2 and cols[1] == COLLABORATOR:
            top = top_level(cols[0], known)
            if top in known:
                known[top] = True
    return {t: COLLABORATOR if known[t] else DATA for t in sorted(known)}


LOGIC = "data type with logic"  # Coupling.Collaborators.logic's verdict text, `<LOGIC>: N methods, total cognitive C`


def logic_whys(collaborators_text: str, types: List[str]) -> Dict[str, str]:
    """Each top-level type that is a collaborator only because it is a DATA TYPE WITH LOGIC (too many methods or decisions
    to count as data: Coupling.Collaborators.logic), with the measure's why (`data type with logic: 5 methods, ...`)."""
    known = {t: False for t in types}
    out: Dict[str, str] = {}
    for cols in (line.split("\t") for line in collaborators_text.splitlines()):
        if len(cols) >= 3 and cols[1] == COLLABORATOR and cols[2].startswith(LOGIC):
            top = top_level(cols[0], known)
            if top in known:
                out.setdefault(top, cols[2])
    return out


def risen_fanouts(current: Mapping[Tuple[str, str], int], baseline: Mapping[Tuple[str, str], int]) -> List[str]:
    """The classes whose fan-out row is new or rose past the baseline's."""
    return [key for (kind, key), value in current.items() if kind == "fanout" and value > baseline.get((kind, key), -1)]


def flip_notes(to_collaborator: List[str], whys: Mapping[str, str], risen: Sequence[str], targets: Mapping[str, Set[str]]) -> List[str]:
    """What the ratchet says of the types that became collaborators: each flip, then its cause for the rises."""
    return [f"{t} is a collaborator now, was data: it counts in fan-out and abstractness" for t in to_collaborator] + \
        flip_causes(to_collaborator, whys, risen, targets)


def flip_causes(to_collaborator: List[str], whys: Mapping[str, str], risen: Sequence[str], targets: Mapping[str, Set[str]]) -> List[str]:
    """For each type that flipped from data to collaborator through its logic: the fan-out rows that rose and reference it, so
    a rise is named for its cause (the data type that gained a method), not only for the classes that rose."""
    known = {t: False for t in to_collaborator}
    out: List[str] = []
    for t in to_collaborator:
        if t not in whys:
            continue
        hit = [c for c in risen if any(top_level(x, known) == t for x in targets.get(c, ()))]
        out.append(f"{t} is the cause of {len(hit)} fan-out row(s) rising ({whys[t]}): it was data and now counts as a collaborator in"
                   f" {', '.join(hit) if hit else 'every class using it'}; cut a method from it (a pure helper beside it, a smaller type) to make it data again")
    return out


def flips(before: Verdicts, after: Verdicts) -> Tuple[List[str], List[str]]:
    """The types whose verdict changed between two verdict sets (a type in only one is new or gone, no flip): the ones
    that became DATA (the guarded direction) and the ones that became collaborators."""
    to_data = [t for t, v in sorted(after.items()) if v == DATA and before.get(t) == COLLABORATOR]
    to_collaborator = [t for t, v in sorted(after.items()) if v == COLLABORATOR and before.get(t) == DATA]
    return to_data, to_collaborator


def unrecorded(recorded: Verdicts, measured: Verdicts) -> List[str]:
    """Where the file is behind the measure, the guarded flip into the data bucket aside (it is refused on its own,
    trailer and all): a type new, gone or turned collaborator -- what `update` writes, no trailer needed."""
    out = [f"{t}: new, measured {v}" for t, v in sorted(measured.items()) if t not in recorded]
    out += [f"{t}: recorded {v}, gone" for t, v in sorted(recorded.items()) if t not in measured]
    return out + [f"{t}: recorded {DATA}, measured {COLLABORATOR}" for t in flips(recorded, measured)[1]]


def unrecorded_lines(behind: List[str]) -> List[str]:
    """THE CLASSIFICATION'S RECORD (the fall lock's model): what is said when the file lags the measure, with the command."""
    if not behind:
        return []
    return [f"THE CLASSIFICATION IS NOT RECORDED ({VERDICTS_PATH} is behind the code, {len(behind)} types): run"
            " `scripts/coupling-report --update` and commit it with the change (no trailer), so no later update rewrites them:",
            *(f"  - {b}" for b in behind[:20]), *([f"  - ... and {len(behind) - 20} more"] if len(behind) > 20 else [])]


def verdict_file(measured: Verdicts) -> str:
    return HEADER + "".join(f"{t}\t{v}\n" for t, v in sorted(measured.items()))


def verdict_rises(before: str, after: str) -> List[str]:
    """The types a verdict file's text moved into the data bucket between two texts (THE CLASSIFICATION)."""
    return [f"{t} was a collaborator, is data" for t in flips(parse_verdicts(before), parse_verdicts(after))[0]]


def data_bucket_notice(to_data: Sequence[str]) -> List[str]:
    """The refusal's lines for the collaborators that measure as data now: none when none moved."""
    if not to_data:
        return []
    return ["A TYPE MOVED INTO THE DATA BUCKET (" + VERDICTS_PATH + " still has it a collaborator): it drops out of every fan-out"
            " and abstractness count, so it is a loosening -- record it with scripts/coupling-report --update and commit that"
            " with `Coupling: <why it is data, not a collaborator>`:",
            *(f"  - {t} was a collaborator, is data" for t in to_data)]


def comparable(collaborators_path: str, fanouts: Optional[Fanouts], verdicts_text: Optional[str]) -> Optional[Tuple[Fanouts, str]]:
    """The measure's fanouts and the recorded verdicts when all the files are there to be compared, else None."""
    return (fanouts, verdicts_text) if collaborators_path and fanouts is not None and verdicts_text is not None else None


def verdict_report(recorded_text: str, collaborators_text: str, fanouts: Fanouts, risen: Sequence[str]) -> Tuple[List[str], bool]:
    """The lines THE CLASSIFICATION says of the recorded file against the measure, and whether any is refused: a type
    flipped to a collaborator (said), a collaborator that is data now or a file behind the measure (refused)."""
    recorded = parse_verdicts(recorded_text)
    types = sorted(fanouts[0])
    measured = measured_verdicts(collaborators_text, types)
    to_data, to_collaborator = flips(recorded, measured)
    notes = flip_notes(to_collaborator, logic_whys(collaborators_text, types), risen, fanouts[1])
    behind = unrecorded(recorded, measured)
    return ([f"coupling: {note}" for note in notes] + data_bucket_notice(to_data) + unrecorded_lines(behind),
            bool(behind) or bool(to_data))


def rendered(lines: List[str]) -> str:
    return "".join(f"{line}\n" for line in lines)


def read_verdicts() -> Optional[str]:
    """The recorded verdict file's text, None without one."""
    return ci_machine.read_text(VERDICTS_PATH) if ci_machine.exists(VERDICTS_PATH) else None


def check_verdicts(rise_refused: RiseRefused, ranges: List[str], collaborators_path: str, fanouts_path: str,
                   risen: Sequence[str] = ()) -> bool:
    """THE CLASSIFICATION: the types whose measured verdict flipped from the recorded one (test/resources/
    coupling-collaborators.tsv) are said; a collaborator that is data now is refused until the file records it, and a
    commit of a range recording it without its own `Coupling:` trailer is refused too. Whether any is refused."""
    found = comparable(collaborators_path, read_fanouts(fanouts_path), read_verdicts())
    if found is None:
        return False
    fanouts, recorded = found
    lines, failed = verdict_report(recorded, ci_machine.read_text(collaborators_path), fanouts, risen)
    print(rendered(lines), end="")

    return any([failed, *map(functools.partial(range_refused, rise_refused, recorded), ranges)])


def range_refused(rise_refused: RiseRefused, recorded: str, rng: str) -> bool:
    """Whether the range moved a type into the data bucket without a `Coupling:` trailer on the commit recording it."""
    return rise_refused(rng, VERDICTS_PATH, f"A TYPE MOVED INTO THE DATA BUCKET in {rng} with no `Coupling: <why>` trailer"
                        " on the commit recording it:", verdict_rises(file_at(rng.split("..")[0], VERDICTS_PATH), recorded),
                        verdict_rises)


def update_all(current_path: str, baseline_path: str, fanouts_path: str, collaborators_path: str) -> int:
    """`update` (the module docstring): the baseline and, given the measured verdicts, the classification file."""
    sides, written = update(current_path, baseline_path)
    code = int(baseline_ratchet.say_rises("coupling_ratchet", baseline_path, rises_recorded(sides, written)))  # files written all the same
    fanouts = recordable(collaborators_path, read_fanouts(fanouts_path))
    if fanouts is not None:
        ci_machine.write_text(VERDICTS_PATH, verdict_file(measured_verdicts(ci_machine.read_text(collaborators_path), sorted(fanouts[0]))))
    return code


def recordable(collaborators_path: str, fanouts: Optional[Fanouts]) -> Optional[Fanouts]:
    """The fanouts when the measured verdicts can be recorded (the collaborators file named and the fanouts read), else None."""
    return fanouts if collaborators_path else None
