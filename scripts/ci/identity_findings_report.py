#!/usr/bin/env python3
"""THE IDENTITY FINDINGS REPORT: the newest recording's whole-corpus findings, one GitHub issue per country.

What a recording brings -- a suspect take no label judges, a take a label calls wrong, a screening marker left in a
listing's query, a slot field read off the wrong node, an allowlist entry it no longer breaks -- is DATA: no commit made
it, so no build fails on it (the identity takes check fails only what a commit's code made, base against head). It is
triaged from here instead. Each `Record scrape fixtures` run's convergence rows leave it in their diagnostics artifact
(`convergence-diagnostics-<cc>-convergence`):

  <cc>-suspect-unjudged.txt               suspect|wrong|catalogue <TAB> venues <TAB> rawTitle <TAB> film <TAB> title <TAB> reasons
                                          (CountryConvergenceBehaviour's suspect audit; `catalogue`: one catalogue id
                                          whose listings were taken as two films, CatalogueSplits, a row per side)
  corpus-shape-recorded-<cc>-<spec>.txt   finding|stale <TAB> venue <TAB> listing <TAB> what (CorpusShapeSpec)
  <cc>-served-<check>.txt                 `# corpus-run <run>`, then what <TAB> subject <TAB> line (tools.ServedFindings: the
                                          served-corpus checks -- a card with nothing under it, a venue whose own year and
                                          director deny its film; optional, a recording made before them has none). What
                                          the recording's own suite finds a verify passes as the data's: it lands here.

Per country this updates ONE issue, "Identity findings: <cc>", in place: every finding with its ready triage commands,
when it was first seen, and its age. A suspect the identity judgements have judged (or tolerate in scope `served`) since the recording is
dropped at once; the rest drop when a recording no longer carries them. An empty report closes the issue; a finding
reopens it. First-seen dates ride in the issue body, so the report needs no store of its own. A row whose diagnostics
lack either file (its suite died before the audit) reports nothing for its country: the issue stays as it was.

COUNTRIES DISAGREE: with --countries-disagree DIR (the LOCAL prod mirror's light export, written by
`scripts/ci/countries_disagree.py --mirror mongodb://127.0.0.1:28017 --data DIR`), each issue also lists the titles the
country bills in the same week as another country that one of them takes as a film no other country takes
(countries_disagree.py). A triage list beside the findings, never aged: CI has no mirror, so only a run given the
export carries it.

AGE LIMIT: a finding untriaged for more than --max-age-days (3) days is OVERDUE: marked in its country's issue (assigned
to the owner), warned in the log, and `overdue=true` in $GITHUB_OUTPUT for the workflow's report job. It never turns the
run red (the owner, 2026-10-27: CI red means only a regression; a deadline becomes a task): the 3-day red had kept this
report red for days, and that noise is why its red got ignored.

usage: identity_findings_report.py [--run RUN] [--countries pl,de,uk,es,us] [--judgements F] [--today D]
         [--max-age-days N] [--assignee LOGIN] [--server URL] [--repo OWNER/NAME] [--work DIR] [--dry-run]
         [--countries-disagree DIR]
--run defaults (also when empty) to the newest completed `Record scrape fixtures` run on main.
Exit 0 when the report was made (overdue findings included), 2 when there is no recording to report, no country's
findings could be read, or a country's issue could not be read or written.
"""

import argparse
import datetime
import hashlib
import json
import os
import re
import shlex
import subprocess
import sys
from typing import Any, Callable, Collection, Dict, Iterable, List, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import countries_disagree  # noqa: E402
import gh_bounded  # noqa: E402
from identity_judgements import judgements_of, label_of, normalise  # noqa: E402  (the one reading of a judgement)
from seams.tool_files import Files  # noqa: E402  (identity_judgements put scripts/lib on the path)

COUNTRIES = ["pl", "de", "uk", "es", "us"]
Finding = Dict[str, Any]  # one finding: id, kind, venue(s), rawTitle, film, what, ...
RunGh = Callable[..., str]  # `gh` run with its arguments, its stdout
STATE = re.compile(r"<!-- identity-findings-state: (\{.*?\}) -->", re.S)


def title_of(cc: str) -> str:
    return f"Identity findings: {cc}"


def read_findings(files: Files, directory: str, cc: str) -> Optional[List[Dict[str, str]]]:
    """The findings a convergence row's diagnostics hold for `cc`, each a dict with its `id`; None unless they hold
    both the suspect file and a corpus-shape file. Each is written findings or none, so one missing is a half the row
    never reached (a suite that died before its audit): reporting the other alone would drop -- and close -- findings
    nobody looked for."""
    names = files.list(directory, ".txt") if files.is_dir(directory) else []
    shapes = [n for n in names if n.startswith(f"corpus-shape-recorded-{cc}-")]
    if f"{cc}-suspect-unjudged.txt" not in names or not shapes:
        return None
    out = suspect_findings(files, files.path(directory, f"{cc}-suspect-unjudged.txt"))
    for name in shapes:
        out += shape_findings(files, files.path(directory, name), name[len(f"corpus-shape-recorded-{cc}-"):-len(".txt")])
    for name in (n for n in names if n.startswith(f"{cc}-served-")):
        out += served_file_findings(files, files.path(directory, name), name[len(f"{cc}-served-"):-len(".txt")])
    return merged(out)


def tab_rows(files: Files, path: str, width: int) -> List[List[str]]:
    """The tab-separated lines of `path` with at least `width` columns."""
    return [cols for cols in (line.split("\t") for line in files.read_text(path).splitlines()) if len(cols) >= width]


def suspect_findings(files: Files, path: str) -> List[Dict[str, str]]:
    out: List[Dict[str, str]] = []
    for kind, venues, raw, film, title, reasons in (cols[:6] for cols in tab_rows(files, path, 6)):
        out.append({"kind": kind, "venue": venues.split(", ")[0], "venues": venues, "rawTitle": raw, "film": film,
                    "title": title, "what": reasons, "id": f"{kind}|{normalise(raw)}|{film}"})
    return out


def shape_findings(files: Files, path: str, spec: str) -> List[Dict[str, str]]:
    out: List[Dict[str, str]] = []
    for cols in tab_rows(files, path, 3):
        kind, venue, listing = cols[:3]
        out.append({"kind": f"shape-{kind}", "spec": spec, "venue": venue, "venues": venue, "rawTitle": listing,
                    "what": cols[3] if len(cols) > 3 else "", "id": f"shape|{spec}|{kind}|{normalise(listing)}"})
    return out


def served_file_findings(files: Files, path: str, check: str) -> List[Dict[str, str]]:
    out: List[Dict[str, str]] = []
    for cols in tab_rows(files, path, 3):
        what, subject, said = cols[:3]
        if not what.startswith("#"):
            out.append({"kind": "served", "spec": check, "venue": "", "venues": "read model", "rawTitle": subject,
                        "what": f"{what}: {said}", "id": f"served|{check}|{what}|{subject}"})
    return out


def merged(findings: Iterable[Finding]) -> List[Finding]:
    """One finding a billing (its id): a chain's listing at every venue billing it -- Cineworld's "Arrietty (4K
    Restoration) Experience It In IMAX" at twenty -- is one thing to triage, its venues listed together."""
    out: Dict[str, Finding] = {}
    for f in findings:
        if f["id"] in out:
            kept = out[f["id"]]
            venues = kept["venues"].split(", ") + [v for v in f["venues"].split(", ") if v not in kept["venues"].split(", ")]
            kept["venues"] = ", ".join(venues)
        else:
            out[f["id"]] = dict(f)
    return list(out.values())


def still_unjudged(finding: Finding, labels: Any, baseline: Collection[Tuple[str, str]]) -> bool:
    """Whether a suspect the recording found is still unjudged by the identity judgements as they stand now: a
    judgement made since the recording takes it off the report at once."""
    if finding["kind"] not in JUDGED_TAKES:
        return True
    venues = [v for v in finding["venues"].split(", ") if v] or ["*"]
    if any(label_of(labels, venue, finding["rawTitle"], finding["film"]) is not None for venue in venues):
        return False
    return (normalise(finding["rawTitle"]), finding["film"]) not in baseline


def first_seen_of(body: Optional[str]) -> Dict[str, str]:
    """{finding's state key: first-seen date} a previous report's body carries."""
    match = STATE.search(body or "")
    if not match:
        return {}
    try:
        state = json.loads(match.group(1))
    except ValueError:
        return {}
    return {k: v for k, v in state.items() if isinstance(v, str)}


def commands(cc: str, finding: Finding, recording: str) -> List[str]:
    q = shlex.quote
    venue, raw = finding["venue"], finding["rawTitle"]
    if finding["kind"] in TAKES:
        at = [] if venue in ("", "*") else ["--venue", venue]
        return [" ".join(["scripts/identity-slice", cc] + [q(a) for a in at] + ["--title", q(raw), "--recording", recording]),
                " ".join(["scripts/identity-slice", cc, "--explain"] + [q(a) for a in at] + ["--title", q(raw)]),
                " ".join(["scripts/label-lookup", cc, "--title", q(raw)] + [q(a) for a in at])]
    if finding["kind"] == "served":  # names a film and venue, not a listing to trace
        return []
    trace = ["scripts/title-trace", q(raw), "--country", cc] + ([] if venue in ("", "*") else ["--venue", q(venue)])
    out = [" ".join(trace)]
    if venue not in ("", "*"):
        out.append(" ".join(["scripts/venue-replay", cc, q(venue), "--recording", recording, "--title", q(raw), "--fields"]))
    return out


TAKES = ("suspect", "wrong", "catalogue")  # findings about a listing's take: its film shown, sliced to triage
JUDGED_TAKES = ("suspect", "catalogue")    # ... that a judgement of the film settles

SECTIONS = [
    ("suspect", "Suspect takes no label judges",
     "Judge the film into `test/resources/fixtures/identity-judgements.tsv` -- `right`, or `wrong` and fixed."),
    ("wrong", "Takes a label calls wrong",
     "The recording still takes a film labelled wrong: fix the rule that takes it."),
    ("catalogue", "One catalogue id naming two films",
     "A catalogue names one film by one id, so one side is wrong -- or the feed filed a namesake under the id and its "
     "copied facts with it. Judge each side's film into `test/resources/fixtures/identity-judgements.tsv`."),
    ("shape-finding", "Corpus-shape findings",
     "A screening marker left in a query (SearchQueryMarkers) or a slot field read off the wrong node "
     "(CinemaSlotInvariants): fix the title rule or the parser, or allowlist the listing with why."),
    ("shape-stale", "Allowlist entries the recording no longer breaks",
     "Drop the entry from the spec's allowlist (the backlog only shrinks)."),
    ("served", "Served-corpus findings",
     "The recording's own suite and its verify both found it (tools.ServedFindings), so no commit made it: a venue's "
     "own data -- a placeholder listing, a year or director that denies its film -- or a gap the code has always had "
     "on it. Fix the rule or the parser that could avoid it; a re-pin refuses this recording while it stands."),
]


BODY_LIMIT = 60000  # GitHub refuses an issue body over 65,536 characters


def render(cc: str, findings: List[Finding], seen: Dict[str, str], today: datetime.date, max_age: int, run: str, run_url: str,
           disagree: Sequence[str] = ()) -> Tuple[str, int]:
    """(issue body, overdue count): each billing in full, its triage commands too, while the body fits; the rest as one
    line each."""
    everything = 10 ** 6
    for detailed, listed in ((everything, everything), (40, everything), (15, everything), (5, everything), (0, everything),
                             (0, 200), (0, 100), (0, 30)):
        body, overdue = render_at(cc, findings, seen, today, max_age, run, run_url, detailed, listed, disagree)
        if len(body) <= BODY_LIMIT:
            break
    return body, overdue


def state_key(finding_id: str) -> str:
    """A finding's key in the body's state: short, so the state of hundreds of findings fits beside them."""
    return hashlib.sha1(finding_id.encode("utf-8")).hexdigest()[:16]


def _preamble(cc: str, findings: List[Dict[str, Any]], overdue: List[Dict[str, Any]], run: str, run_url: str, max_age: int) -> List[str]:
    """The issue's title line, the recording's finding count and the standing note."""
    counts = (f"Recording [run {run}]({run_url}): **{len(findings)} finding(s)**, **{len(overdue)} untriaged for more than "
              f"{max_age} days**." if findings else f"Recording [run {run}]({run_url}): no finding to triage.")
    return [f"# {title_of(cc)}", "", counts, "",
            "These are the RECORDING's: no commit made them, so no build fails on them -- the identity takes check fails "
            "only what a commit's code makes, base against head. A finding untriaged for more than "
            f"{max_age} days is marked overdue here (⏰). A suspect judged into identity-judgements.tsv leaves this issue on "
            "the next report; the rest leave when a recording no longer carries them. Updated in place by "
            "`scripts/ci/identity_findings_report.py`."]


def _finding_lines(cc: str, kind: str, f: Dict[str, Any], seen: Dict[str, str], age: int, flag: str, run: str, detailed: bool) -> List[str]:
    """One finding: its heading and triage commands (`detailed`), else a bullet."""
    film = f" → {f['film']} {f.get('title', '')}".rstrip() if kind in TAKES else ""
    where = f" · {f['spec']}" if f.get("spec") else ""
    facts = f"{f['venues']}{where} · first seen {seen[f['id']]} ({age} d) · {f['what']}"
    if not detailed:
        return [f"- {flag}**{f['rawTitle']}**{film} -- {facts}"]
    triage = commands(cc, f, run)
    return ["", f"### {flag}{f['rawTitle']}{film}", facts] + (["", "```sh"] + triage + ["```"] if triage else [])


def _section_lines(cc: str, kind: str, heading: str, how: str, group: List[Dict[str, Any]], seen: Dict[str, str],
                   age: Callable[[Dict[str, Any]], int], max_age: int, run: str, detailed: int, listed: int) -> List[str]:
    """One section: its heading, how to read it and its findings, the oldest first: the first `detailed` with their
    triage commands, up to `listed` as bullets, the rest as a pointer to the run's artifact."""
    lines = ["", f"## {heading} ({len(group)})", "", how]
    shown = group[:max(detailed, listed)]
    for n, f in enumerate(shown):
        flag = "⏰ " if age(f) > max_age else ""
        lines += _finding_lines(cc, kind, f, seen, age(f), flag, run, n < detailed)
    if len(group) > len(shown):
        lines.append(f"- … and {len(group) - len(shown)} more: the run's `convergence-diagnostics-{cc}-convergence` artifact")
    return lines


def render_at(cc: str, findings: List[Dict[str, Any]], seen: Dict[str, str], today: datetime.date, max_age: int, run: str,
              run_url: str, detailed: int, listed: int, disagree: Sequence[str] = ()) -> Tuple[str, int]:
    def age(f: Dict[str, Any]) -> int:
        return (today - datetime.date.fromisoformat(seen[f["id"]])).days
    overdue = [f for f in findings if age(f) > max_age]
    lines = _preamble(cc, findings, overdue, run, run_url, max_age)
    for kind, heading, how in SECTIONS:
        group = sorted((f for f in findings if f["kind"] == kind), key=lambda f: (-age(f), f["rawTitle"]))
        if group:
            lines += _section_lines(cc, kind, heading, how, group, seen, age, max_age, run, detailed, listed)
    lines += list(disagree)
    state = {state_key(f["id"]): seen[f["id"]] for f in findings}
    lines += ["", f"<!-- identity-findings-state: {json.dumps(state, ensure_ascii=False, sort_keys=True)} -->", ""]
    return "\n".join(lines), len(overdue)


def gh(args: List[str], stdin: Optional[str] = None) -> str:
    """Run gh; its stdout. Raises on failure, and past its time limit."""
    return gh_bounded.gh(args, input=stdin)


def find_issue(cc: str, run_gh: RunGh) -> Optional[Tuple[int, str, str]]:
    """(number, state, body) of the country's issue, or None."""
    listed = json.loads(run_gh(["issue", "list", "--state", "all", "--search", f'in:title "{title_of(cc)}"',
                                "--json", "number,title,state,body", "--limit", "20"]) or "[]")
    exact = [i for i in listed if i["title"] == title_of(cc)]
    if not exact:
        return None
    issue = max(exact, key=lambda i: i["number"])
    return issue["number"], issue["state"], issue["body"]


def publish(cc: str, body: str, has_findings: bool, run_gh: RunGh, assignee: Optional[str]) -> str:
    """Create, update, reopen or close the country's issue so it says `body`."""
    issue = find_issue(cc, run_gh)
    if issue is None:
        if has_findings:
            run_gh(["issue", "create", "--title", title_of(cc), "--body", body] + (["--assignee", assignee] if assignee else []))
            return "opened"
        return "none"
    number, state, _ = issue
    run_gh(["issue", "edit", str(number), "--body", body])
    if has_findings and state != "OPEN":
        run_gh(["issue", "reopen", str(number)])
        return "reopened"
    if not has_findings and state == "OPEN":
        run_gh(["issue", "close", str(number), "--comment", "No finding left to triage."])
        return "closed"
    return "updated"


def _unjudged_findings(files: Files, cc: str, run: str, directory_of: Callable[[str], str], judgements_path: Optional[str]) -> Optional[List[Dict[str, Any]]]:
    """The country's findings no judgement covers yet; None (said) where the run left no suspect or corpus-shape file."""
    found = read_findings(files, directory_of(cc), cc)
    if found is None:
        print(f"::warning::{title_of(cc)}: run {run} left no suspect file or no corpus-shape file for {cc} -- "
              "its issue stays as it was")
        return None
    labels, _, baseline = judgements_of(files, judgements_path, cc)
    return [f for f in found if still_unjudged(f, labels, baseline)]


def _write_issue(cc: str, found: List[Dict[str, Any]], today: datetime.date, max_age: int, run: str, run_url: str, run_gh: RunGh,
                 assignee: Optional[str], dry_run: bool, disagree_of: Callable[[str], List[str]]) -> Tuple[int, str]:
    """(overdue findings, what happened to the country's issue): rendered from the issue's own first-seen state."""
    issue = None if dry_run else find_issue(cc, run_gh)
    seen = first_seen_of(issue[2] if issue else "")
    seen = {f["id"]: seen.get(state_key(f["id"]), today.isoformat()) for f in found}
    disagree = disagree_of(cc)
    body, overdue = render(cc, found, seen, today, max_age, run, run_url, disagree)
    return overdue, "dry run" if dry_run else publish(cc, body, bool(found or disagree), run_gh, assignee)


def report(files: Files, countries: Iterable[str], run: str, directory_of: Callable[[str], str], judgements_path: Optional[str],
           today: datetime.date, max_age: int, run_url: str, run_gh: RunGh, assignee: Optional[str], dry_run: bool,
           disagree_of: Callable[[str], List[str]] = lambda cc: []) -> Tuple[int, int, int]:
    """(overdue total, countries read, countries whose issue gh could not read or write). `disagree_of(cc)`: the
    country's "countries disagree" section lines."""
    overdue_total, read, unwritten = 0, 0, 0
    for cc in countries:
        found = _unjudged_findings(files, cc, run, directory_of, judgements_path)
        if found is None:
            continue
        read += 1
        try:
            overdue, outcome = _write_issue(cc, found, today, max_age, run, run_url, run_gh, assignee, dry_run, disagree_of)
        except subprocess.CalledProcessError as e:
            # one country's issue gh cannot reach is that country's no verdict: the others still report
            print(f"::error title={title_of(cc)}::gh could not read or write its issue: {(e.stderr or '').strip() or e}")
            unwritten += 1
            continue
        overdue_total += overdue
        print(f"{title_of(cc)}: {len(found)} finding(s), {overdue} overdue -- issue {outcome}")
        if overdue:
            print(f"::warning title={title_of(cc)}::{overdue} finding(s) untriaged for more than {max_age} days (overdue)")
    return overdue_total, read, unwritten


def download(files: Files, run: str, cc: str, work: str, run_gh: RunGh) -> str:
    """The row's diagnostics artifact of `run`, unpacked under `work`; the directory (empty when there is none). Emptied
    first: a `--work` reused from an earlier run would otherwise refuse to unpack ("file exists") and leave that run's
    files to be reported as this one's."""
    target = files.path(work, cc)
    files.remove_tree(target)
    files.make_directories(target)
    try:
        run_gh(["run", "download", str(run), "--name", f"convergence-diagnostics-{cc}-convergence", "--dir", target])
    except subprocess.CalledProcessError as e:
        print(f"::warning::run {run}: no convergence-diagnostics-{cc}-convergence artifact ({(e.stderr or '').strip()})")
    return target


def newest_recording(run_gh: RunGh) -> Optional[str]:
    """The newest completed `Record scrape fixtures` run on main, or None. Main's only: a branch recording pins nothing
    anyone replays."""
    listed = json.loads(run_gh(["run", "list", "--workflow", "Record scrape fixtures", "--branch", "main",
                                "--status", "completed", "--limit", "1", "--json", "databaseId"]) or "[]")
    return str(listed[0]["databaseId"]) if listed else None


def _parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser()
    p.add_argument("--run", default="", help="the Record scrape fixtures run whose recording to report "
                                             "(default the newest completed one on main)")
    p.add_argument("--countries", default=",".join(COUNTRIES))
    p.add_argument("--judgements", default="test/resources/fixtures/identity-judgements.tsv")
    p.add_argument("--today", help="YYYY-MM-DD, default today (UTC)")
    p.add_argument("--max-age-days", type=int, default=3)
    p.add_argument("--assignee", default="")
    p.add_argument("--server", default=ci_machine.environment().get("GITHUB_SERVER_URL", "https://github.com"))
    p.add_argument("--repo", default=ci_machine.environment().get("GITHUB_REPOSITORY", ""))
    p.add_argument("--work", default="identity-findings")
    p.add_argument("--diagnostics", help="read <dir>/<cc>/ instead of downloading the run's artifacts")
    p.add_argument("--dry-run", action="store_true", help="print the bodies' verdicts, touch no issue")
    p.add_argument("--countries-disagree", metavar="DIR",
                   help="the local prod mirror's light export (countries_disagree.py --mirror): add the section")
    return p


def countries_of(text: str) -> List[str]:
    """The country codes of a comma list, empty items dropped."""
    return [c for c in text.split(",") if c]


def _directory_of(a: argparse.Namespace, cc: str, run_gh: RunGh, files: Files) -> str:
    """The country's diagnostics: under --diagnostics when given, else the run's artifact downloaded."""
    return os.path.join(a.diagnostics, cc) if a.diagnostics else download(files, a.run, cc, a.work, run_gh)


def _disagreeing(a: argparse.Namespace, files: Files) -> List[countries_disagree.Title]:
    """The countries-disagree findings of --countries-disagree's export; none without it."""
    return countries_disagree.read_found(files, a.countries_disagree, a.judgements) if a.countries_disagree else []


def _report_run(a: argparse.Namespace, today: datetime.date, run_gh: RunGh, files: Files) -> Tuple[int, int, int]:
    """(overdue, countries read, issues unwritten) of reporting run `a.run`'s findings."""
    disagreeing = _disagreeing(a, files)
    return report(files, countries_of(a.countries), a.run, lambda cc: _directory_of(a, cc, run_gh, files), a.judgements,
                  today, a.max_age_days, f"{a.server}/{a.repo}/actions/runs/{a.run}", run_gh, a.assignee, a.dry_run,
                  lambda cc: countries_disagree.section(disagreeing, cc))


def main(argv: Optional[Sequence[str]], run_gh: RunGh, files: Files) -> int:
    a = _parser().parse_args(argv)
    a.run = a.run or newest_recording(run_gh)
    if not a.run:
        print("::error::no completed Record scrape fixtures run to report")
        return 2
    print(f"reporting the findings of recording run {a.run}")
    today = datetime.date.fromisoformat(a.today) if a.today else datetime.datetime.fromtimestamp(ci_machine.wall(), datetime.timezone.utc).date()
    overdue, read, unwritten = _report_run(a, today, run_gh, files)
    if read == 0:
        print(f"::error::run {a.run} left no country's findings -- nothing was reported")
        return 2
    if ci_machine.environment().get("GITHUB_OUTPUT"):
        files.append_text(ci_machine.environment()["GITHUB_OUTPUT"], f"overdue={'true' if overdue else 'false'}\n")
    return 2 if unwritten else 0


if __name__ == "__main__":
    sys.exit(main(None, gh, Files.here()))
