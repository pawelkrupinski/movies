#!/usr/bin/env python3
"""THE IDENTITY JUDGEMENTS LINT: the one judgements file (identity_judgements.PATH) is well formed, and agrees with the
files that lean on it, before a push lands.

Every gate that judges a take reads identity-judgements.tsv. Over 2026-10-13/14 the disagreements below each landed and
turned a gate red after the push, where nothing ran them before it:

  store      a blank line (65884e94e's broke LabelsExportSpec's byte-for-byte round trip), or a row breaking the file's
             rules (identity_judgements.problems): a second row for one listing and film (a
             listing judged both right and wrong, or a union merge that doubled one), a key not normalised (double
             spaces), a word outside the vocabulary, a known-wrong row naming no scope or reason, an undecided suspect
             added after the suspect gate was armed, an accepted-loss of a take judged RIGHT -- 19890b7a5 accepted four
             Romeo & Juliet takes it called right, lost to a guard; the right fix is the guard, never the acceptance (a
             trade the policy allows says so: state accepted-right-loss, named on every run).
  accepted   an accepted loss whose listing the judgements call RIGHT at its venue (a "*" row) or whose own reason says
             so ("a right take lost"), but whose state is not accepted-right-loss.
  scattered  a billing judged WRONG one venue at a time at five venues or more, with no row for every venue ("*"):
             911d8f486 labelled 81 of 82 Odeons' "We're Going on a Bear Hunt+Tiger Who Came to..." and 7 of 8 DE
             "Triple: Der Herr der Ringe" venues; the one left out (Peterborough, Schwerin) failed the takes check when
             e741882f6 dropped the wrong take everywhere.
  tolerated  a known-wrong row whose film the judgements call right at every venue ("*").
  repeated   a venue's row saying what its "*" row says -- the same verdict, state and scope for the same listing and
             film: it overrides the "*" row with itself, and drifts from it the day one of them is edited (51 of them on
             2026-10-16, e.g. DE Zeughauskino's "Camp der Verlorenen", PL "Lalka" imdb:tt0064570 at three venues).
  expected   a checked-in expectation encoding a take the judgements call WRONG: an expected-matches.tsv line, or a film
             of expected-hard-clusters-<cc>.txt (c151636f1 regenerated PL's to the 2007 "Ktos calkiem obcy", wrong at every
             venue) -- unless a known-wrong row of scope hard-clusters stands for it; such a row no expectation needs any
             more fails as stale.
  served     with --served (a convergence leg's `<cc>-takes/<cc>.json.gz` diagnostics): a SERVED take the judgements call
             wrong that no known-wrong row of scope served or capture tolerates -- what the leg's suspect gate fails after
             the push (911d8f486's 48 wrong labels: DE, ES red), said before it. With --before (the judgements the push
             started from) only the takes the push newly calls wrong: the leg's takes are the last leg's, whose other
             wrong takes the code since may have cured. With --replay-head too, those newly-wrong takes are replayed at
             the PUSHED code (scripts/identity-slice --batch, a handful of listings) and only the ones it still serves
             fail: a push that judges a take wrong and cures it lands (Der Diplomat, Blutgericht in Texas, 2026-10-14).
             Where the slice cannot run, the finding stands (refused) on the last leg's takes, said as "could not replay".

usage: identity_judgements_lint.py [--root DIR] [--served FILE.json.gz ...] [--before FILE] [--replay-head]
Exit 1 on any finding, 2 on unreadable input.
"""

import argparse
import gzip
import json
import os
import re
import sys
import unicodedata
from collections import defaultdict
from typing import Any, Callable, Dict, Iterable, Iterator, List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_judgements as j  # noqa: E402  (the one reader of the judgements, shared with the takes check)
import identity_takes  # noqa: E402  (the one reader of the take files)
from identity_judgements import label_of, normalise  # noqa: E402
from processes import machine  # noqa: E402  (identity_judgements put scripts/lib on the path)
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

JUDGEMENTS = j.PATH
EXPECTED_MATCHES = identity_takes.EXPECTED_MATCHES
HARD_CLUSTERS = "test/resources/fixtures/corpus/expected-hard-clusters-{cc}.txt"
COUNTRIES = j.COUNTRIES

# A billing judged wrong one venue at a time at this many venues is one "*" row.
SCATTERED_AT = 5

RIGHT_LOST_NOTE = re.compile(r"\bright take(s)? lost\b", re.IGNORECASE)

Finding = Tuple[Tuple[str, ...], str]
Venues = Dict[Tuple[str, str, str], Set[str]]  # (cc, title key, film) -> venues ("*" for every)
Served = Tuple[Tuple[str, ...], str, List[str]]  # a served finding: key, message, the venues serving it
Replay = Callable[[str, List[Tuple[str, str]]], Dict[Tuple[str, str], str]]  # (cc, [(venue, title)]) -> {(venue, title): film}


def key(title: str) -> str:
    """A title as the hard-cluster files key a film: accents folded, lowercased, letters and digits only."""
    folded = unicodedata.normalize("NFKD", title.replace("ł", "l").replace("Ł", "L"))
    return "".join(ch for ch in folded.lower() if ch.isalnum() and not unicodedata.combining(ch))


def store_findings(files: Files, root: str, judged: List[j.Row]) -> List[Finding]:
    blank = [(("store", "blank", str(n)), f"{JUDGEMENTS}:{n}: a blank line -- drop it (the file is rewritten byte for byte)")
             for n in j.blank_lines(files, files.path(root, JUDGEMENTS))]
    return blank + [(("store", r.country, r.venue, normalise(r.rawTitle), r.film), m) for r, m in j.problems(judged)]


def accepted_findings(judged: List[j.Row], labels: Dict[str, j.Labels]) -> List[Finding]:
    out: List[Finding] = []
    for r in judged:
        if r.state != "accepted-loss" or r.verdict == "right":  # a right verdict is the store's own finding
            continue
        title = normalise(r.rawTitle)
        verdict = label_of(labels[r.country], r.venue, title, r.film)
        if verdict == "right" or RIGHT_LOST_NOTE.search(r.reason):
            why = "the judgements call it right" if verdict == "right" else "its own reason calls it right"
            out.append((("accepted", r.country, r.venue, title, r.film),
                        f"an accepted loss of {r.film} at {r.venue} | {title}, a take {why}: fix the rule that loses it, never "
                        f"accept it (or, a trade the policy allows, judge it right with state accepted-right-loss)"))
    return out


def scattered_findings(judged: List[j.Row]) -> List[Finding]:
    every = {(r.country, normalise(r.rawTitle), r.film) for r in judged if r.venue == "*" and r.verdict == "wrong"}
    venues: Venues = defaultdict(set)
    for r in judged:
        if r.venue != "*" and r.verdict == "wrong":
            venues[(r.country, normalise(r.rawTitle), r.film)].add(r.venue)
    return [(("scattered",) + k, f"the judgements call {k[2]} wrong for {k[0]} '{k[1]}' at {len(v)} venues one by one: "
             f"judge it once for every venue ('*'), or the venue left out fails the takes check")
            for k, v in sorted(venues.items()) if len(v) >= SCATTERED_AT and k not in every]


def repeated_findings(judged: List[j.Row]) -> List[Finding]:
    every = {(r.country, normalise(r.rawTitle), r.film): r for r in judged if r.venue == "*"}
    def same(r: j.Row, s: j.Row) -> bool:
        return (r.verdict, r.state, r.scopes) == (s.verdict, s.state, s.scopes)
    return [(("repeated", r.country, r.venue, normalise(r.rawTitle), r.film),
             f"{r.country} {r.venue} | {r.rawTitle}: {r.film} says what its '*' row says ({r.verdict}, {r.state}"
             f"{', ' + r.scope if r.scope else ''}) -- drop the venue's row")
            for r in judged if r.venue != "*" and (k := (r.country, normalise(r.rawTitle), r.film)) in every and same(r, every[k])]


def tolerated_right_findings(judged: List[j.Row], labels: Dict[str, j.Labels]) -> List[Finding]:
    return [(("tolerated", r.country, r.venue, normalise(r.rawTitle), r.film),
             f"{r.country} {r.venue} | {r.rawTitle}: {r.film} is known-wrong here, but the judgements call it right at every venue")
            for r in judged if r.state == "known-wrong" and labels[r.country].get(("*", normalise(r.rawTitle), r.film)) == "right"]


def expected_match_findings(expected: Iterable[Tuple[Any, ...]], labels: Dict[str, j.Labels]) -> List[Finding]:
    return [(("expected", cc, venue, title, film), f"expected-matches.tsv expects {film} for {cc} {venue} | {title}, "
             f"which the judgements call wrong")
            for _, cc, venue, title, film, _ in expected if label_of(labels[cc], venue, title, film) == "wrong"]


HARD_LINE = re.compile(r"^(?P<key>[^|\t]*)\|[^\t]*\t.*\btmdb=(?P<tmdb>\d+)\b.*\bcinemas=\[(?P<cinemas>[^\]]*)\]")


def judged_venues(judged: Iterable[Any]) -> Tuple[Venues, Venues]:
    """The venues each (country, title key, film) is judged (wrong, right) at."""
    wrong: Venues = defaultdict(set)
    right: Venues = defaultdict(set)
    for r in judged:
        if r.verdict in ("wrong", "right"):
            (wrong if r.verdict == "wrong" else right)[(r.country, key(r.rawTitle), r.film)].add(r.venue)
    return wrong, right


def hard_line_finding(cc: str, m: "re.Match[str]", wrong: Venues, right: Venues) -> List[Finding]:
    film, cinemas = f"tmdb:{m['tmdb']}", {v.strip() for v in m["cinemas"].split(",")}
    k = (cc, m["key"], film)
    denied = {v for v in cinemas if ("*" in wrong[k] or v in wrong[k]) and v not in right[k]}
    if not denied:
        return []
    return [(("expected", cc, "hard-clusters", m["key"], film),
             f"expected-hard-clusters-{cc}.txt expects '{m['key']}' as {film}, which the judgements call wrong: "
             f"the projection withdraws that take (TakeJudgements.withdraw), so the spec cannot come out so "
             f"-- regenerate the file")]


def hard_file_findings(files: Files, cc: str, path: str, wrong: Venues, right: Venues) -> List[Finding]:
    out: List[Finding] = []
    for number, line in enumerate(files.read_text(path).splitlines(), 1):
        m = HARD_LINE.match(line)
        if m:
            out += hard_line_finding(cc, m, wrong, right)
        elif line.strip() and not line.startswith("#") and "tmdb=—" not in line:
            out.append((("expected", cc, "hard-clusters", "unparseable", str(number)),
                        f"expected-hard-clusters-{cc}.txt line {number} matches no known shape, so it was not "
                        f"checked against the judgements: {line.strip()[:80]}"))
    return out


def hard_cluster_findings(files: Files, root: str, judged: Iterable[Any]) -> List[Finding]:
    """The hard-cluster expectations that take a film the judgements call wrong for the billing at one of its cinemas.
    The projection withdraws every such take (TakeJudgements.withdraw, 176074559) -- its venue's or every venue's wrong,
    unless its venue's calls the film right -- so HardClusterConvergenceIntegrationSpec cannot come out so: the file is
    stale (Main #2600), and no known-wrong row can let it stand. A file that is gone while its siblings stay, or a line
    of no known shape, is a finding too: the check would pass over it."""
    wrong, right = judged_venues(judged)
    paths = {cc: files.path(root, HARD_CLUSTERS.format(cc=cc)) for cc in COUNTRIES}
    present = any(files.exists(path) for path in paths.values())
    out: List[Finding] = []
    for cc, path in paths.items():
        if files.exists(path):
            out += hard_file_findings(files, cc, path, wrong, right)
        elif present:
            out.append((("expected", cc, "hard-clusters", "missing"), f"{HARD_CLUSTERS.format(cc=cc)} is missing"))
    return out


def _served_members(files: Files, served_paths: Iterable[str]) -> Iterator[Tuple[str, str, Dict[str, Any]]]:
    """(country, film, member) of every member of a captured decision that took a film."""
    for path in served_paths:
        capture = json.loads(gzip.decompress(files.read_bytes(path)).decode("utf-8"))
        for decision in capture["decisions"]:
            if decision.get("film"):
                for m in decision["members"]:
                    yield capture["country"], f"tmdb:{decision['film']}", m


def _newly_wrong(labels: Mapping[str, Any], listed: Set[Tuple[str, str, str]], before: Optional[Mapping[str, Any]],
                 cc: str, venue: str, title: str, film: str) -> bool:
    """Whether a served listing is judged wrong, tolerated by no known-wrong row, and (given `before`) not wrong already."""
    if (cc, title, film) in listed or label_of(labels[cc], venue, title, film) != "wrong":
        return False
    return before is None or label_of(before[cc], venue, title, film) != "wrong"


def served_findings(files: Files, served_paths: Iterable[str], labels: Mapping[str, Any], listed: Set[Tuple[str, str, str]],
                    before: Optional[Mapping[str, Any]] = None) -> List[Tuple[Tuple[str, ...], str, List[str]]]:
    out = {}
    for cc, film, m in _served_members(files, served_paths):
        title = normalise(m["rawTitle"])
        if not _newly_wrong(labels, listed, before, cc, m["venue"], title, film):
            continue
        k = ("served", cc, title, film)
        out.setdefault(k, (k, f"{cc} serves {film} for '{title}' (at {m['venue']}), which the judgements call wrong and "
                              f"no known-wrong row tolerates: fix it, or make the row known-wrong (scope served) with why", []))
        out[k][2].append(m["venue"])
    return list(out.values())


def at_head(found: List[Served], replay: Replay) -> List[Finding]:
    """The served findings `found` (key, message, venues) judged by the PUSHED code: each listing replayed by `replay`
    (cc, [(venue, title)]) -> {(venue, title): film}, a finding kept only where the head still serves its film; a
    country the replay cannot answer judged by the last leg's takes, said so."""
    out: List[Finding] = []
    by_cc: Dict[str, List[Served]] = defaultdict(list)
    for f in found:
        by_cc[f[0][1]].append(f)
    for cc, fs in sorted(by_cc.items()):
        listings = sorted({(v, f[0][2]) for f in fs for v in f[2][:3]})
        try:
            takes = replay(cc, listings)
        except Exception as e:  # noqa: BLE001 -- any failure to replay falls back, said
            out += [(k, f"{m} [COULD NOT REPLAY the pushed code ({e}); this stands on the last convergence leg's takes, which the code "
                       f"may since have cured: fix the replay (scripts/identity-slice {cc} ... --recording RUN) and push again]")
                    for k, m, _ in fs]
            continue
        for k, m, venues in fs:
            if any(takes.get((v, k[2])) == k[3] for v in venues[:3]):
                out.append((k, f"{m} [the pushed code still serves it]"))
    return out


def batch_text(listings: List[Tuple[str, str]]) -> str:
    """The slice batch file: one `venue<TAB>title` line a listing."""
    return "".join(f"{venue}\t{title}\n" for venue, title in listings)


def require_replayed(code: int, stderr: Optional[str], takes_written: bool) -> None:
    """RuntimeError (with the end of identity-slice's stderr) unless it exited 0 or 3 and wrote its takes."""
    if code not in (0, 3) or not takes_written:
        raise RuntimeError(f"identity-slice exited {code}: {(stderr or '').strip().splitlines()[-1:] or ''}")


def takes_by_listing(rows: Iterable[Mapping[str, str]]) -> Dict[Tuple[str, str], str]:
    """The film each (venue, normalised raw title) took."""
    return {(row["venue"], normalise(row["rawTitle"])): row["film"] for row in rows}


def slice_replay(files: Files, runner: tool_process.Runner, env: Mapping[str, str], command: str) -> Replay:
    """A replay by scripts/identity-slice at the checked-out code: one --batch per country, its takes read off --out."""
    def replay(cc: str, listings: List[Tuple[str, str]]) -> Dict[Tuple[str, str], str]:
        with files.scratch("slice-replay-") as d:
            batch, takes = files.path(d, "batch.tsv"), files.path(d, "takes.tsv")
            files.write_text(batch, batch_text(listings))
            r = runner.capture(tool_process.Command([command, cc, "--batch", batch, "--out", takes], env, timeout=1800))
            require_replayed(r.code, r.stderr, files.exists(takes))
            return takes_by_listing(identity_takes.table(files, takes))
    return replay


def served(found: List[Served], replay: Optional[Replay]) -> List[Finding]:
    return at_head(found, replay) if replay else [(k, m) for k, m, _ in found]


def notices(judged: List[j.Row]) -> List[str]:
    """The policy's explicit exceptions, named on every run: each accepted-right-loss."""
    return [f"accepted-right-loss: {r.country} {r.venue} | {r.rawTitle}: losing {r.film} accepted -- {r.reason}"
            for r in judged if r.state == "accepted-right-loss"]


def lint(files: Files, root: str, served_paths: Sequence[str] = (), before: Optional[str] = None,
         replay: Optional[Replay] = None) -> List[Finding]:
    """Every finding (key, message). `before`: the judgements file the push started from; `replay` (with it): the newly
    wrong served takes judged at the pushed code ([[at_head]])."""
    judged = j.read_at(files, root)
    labels = j.labels_by_country(judged)
    listed = j.tolerated(judged, "served") | j.tolerated(judged, "capture")
    return (store_findings(files, root, judged) + accepted_findings(judged, labels) + scattered_findings(judged)
            + repeated_findings(judged) + tolerated_right_findings(judged, labels)
            + expected_match_findings(identity_takes.expected_matches(files, files.path(root, EXPECTED_MATCHES)), labels) + hard_cluster_findings(files, root, judged)
            + served(served_findings(files, served_paths, labels, listed, j.labels_by_country(j.read(files, before)) if before else None),
                     replay if before else None))


def main(argv: Optional[List[str]], files: Files) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--root", default=".")
    ap.add_argument("--served", nargs="*", default=[])
    ap.add_argument("--before", help="the judgements file the push started from")
    ap.add_argument("--replay-head", action="store_true",
                    help="replay the newly-wrong served takes at the checked-out code (scripts/identity-slice, or $IDENTITY_SLICE)")
    a = ap.parse_args(argv)
    env = machine.environment()
    replay = (slice_replay(files, tool_process.SubprocessRunner(), env, env.get("IDENTITY_SLICE", os.path.join(a.root, "scripts/identity-slice")))
              if a.replay_head else None)
    try:
        findings = lint(files, a.root, a.served, a.before, replay)
        named = notices(j.read_at(files, a.root))
    except (OSError, ValueError, KeyError) as e:
        print(f"identity judgements: unreadable input: {e}", file=sys.stderr)
        return 2
    for message in named:
        print(f"NOTE {message}")
    for _, message in findings:
        print(f"FAIL {message}")
    if findings:
        print(f"identity judgements: {len(findings)} finding(s)")
        return 1
    print("identity judgements: consistent")
    return 0


if __name__ == "__main__":
    sys.exit(main(None, Files.here()))
