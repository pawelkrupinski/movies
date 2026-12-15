"""THE WORDS AND ROWS BEHIND A PYTHON OR JS/TS FAMILY'S SCORE (families.py; quality.FamilyReport's twin, so the three languages
read alike): the ratchet's rows, the ranked report `scripts/family-report --language py|js` prints, the `family` lines
`scripts/ratchet-explain family <root>` reads, the line a refused push prints per family past the limit, and the families KEPT ON
PURPOSE -- dated rows of test/resources/family-exceptions.tsv (`family<TAB><root id><TAB><added><TAB><role>: <why><TAB><limit:
its score>`, a row added or loosened under `Design: <why>`), whose rows the ratchet leaves to that table."""
from __future__ import annotations

import os
import sys
from typing import Callable, Dict, List, Mapping, NamedTuple, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "ci"), os.path.join(os.path.dirname(HERE), "lib")]  # exemptions' engine
import exemptions  # noqa: E402
import families  # noqa: E402
from families import Health, Limits, TypeDef  # noqa: E402

Row = Tuple[str, str, float]
CONTRIBUTORS = 3
EXCEPTIONS = "test/resources/family-exceptions.tsv"
TABLE = exemptions.Table(EXCEPTIONS, trailers={"Design": ("family",)}, standing="Python and JS/TS families kept on purpose")


def component(kind: str) -> str:
    """A component's name as a reader says it (`family-concepts` is "concepts")."""
    return kind[len("family-"):] if kind.startswith("family-") else kind


def label(t: TypeDef) -> str:
    """A member as a reader names it: its name, an anonymous one by what it implements."""
    return t.name or f"{{{' & '.join(t.written)}}}@{t.path.split('/')[-1]}:{t.start}"


def rows(healths: Sequence[Health], limits: Limits) -> List[Row]:
    """The limit rows, then each family past the score limit: its score, and each smell component with a value."""
    out: List[Row] = [("limit", "family", float(limits.score))] + [("limit", k, 0.0) for k in families.COMPONENTS]
    for h in families.past(healths, limits):
        out.append(("family", h.family.root.id, float(h.score())))
        out += [(kind, h.family.root.id, float(n)) for kind, n in h.components() if n > 0]
    return out


def contributors(h: Health) -> List[Tuple[TypeDef, int]]:
    """Each member's smell points (2 a clone, concept or bypass it is in, 1 a method past a limit, 3 a shape it copies as a fake),
    the highest first."""
    points: Dict[str, int] = {}
    by_id: Dict[str, TypeDef] = {}
    shares = [(m, 2) for c in h.clones for m in c.members] + [(m, 2) for c in h.concepts for m in c.members] + \
        [(m, 2) for m in h.bypassing] + [(m, 1) for m, _ in h.over_limit] + [(m, 3) for d in h.drifting for m in d.fakes]
    for m, p in shares:
        points[m.id] = points.get(m.id, 0) + p
        by_id[m.id] = m
    return sorted(((by_id[i], p) for i, p in points.items()), key=lambda mp: (-mp[1], mp[0].path, mp[0].start))


def why(h: Health) -> str:
    """Why the dominant component scores: the shapes behind it, briefly."""
    dominant = h.dominant()
    if dominant is None:
        return "no smell"
    if dominant == "family-clones":
        largest = sorted(h.clones, key=lambda c: (-len(c.members), -c.tokens))[:2]
        return f"{len(h.clones)} clones holding logic among {h.judged} judged members (" + \
            ", ".join(f"{c.tokens} tokens x{len(c.members)}" for c in largest) + ")"
    if dominant == "family-concepts":
        names = sorted(h.concepts, key=lambda c: (-len(c.members), c.name))[:4]
        return f"{len(h.concepts)} helpers repeated across members (" + ", ".join(f"{c.name} x{len(c.members)}" for c in names) + ")"
    if dominant == "family-bypass":
        return f"{len(h.bypassing)} of {len(h.wrapping)} wrapping members bypass " + " / ".join(b.name for b in h.forwarding)
    if dominant == "family-over-limit":
        return f"{len(h.over_limit)} methods past a limit (" + \
            ", ".join(f"{label(m)}.{o.name} {o.what}" for m, o in h.over_limit[:2]) + ")"
    return f"{len(h.drifting)} shapes a fake re-implements (" + \
        ", ".join(f"{d.shape} in {'/'.join(label(f) for f in d.fakes)}" for d in h.drifting[:2]) + ")"


def top(h: Health) -> str:
    return ", ".join(f"{label(m)} {m.where} ({p})" for m, p in contributors(h)[:CONTRIBUTORS])


def past_lines(healths: Sequence[Health], limits: Limits) -> List[str]:
    """One line for each family past the score limit: its rows, dominant component, why, and the members to fix first."""
    out: List[str] = []
    for h in families.past(healths, limits):
        shown = ", ".join([f"family {h.score()}"] + [f"{k} {v}" for k, v in h.components() if v > 0])
        dominant = h.dominant()
        out.append(f"family {h.family.root.id} past {limits.score} (rows: {shown}): "
                   f"{component(dominant) + ': ' + why(h) if dominant else 'no smell'}; fix first: {top(h)}")
    return out


def report(healths: Sequence[Health], limits: Limits, language: str, shown: int = 10) -> List[str]:
    """The top families with their components (scripts/family-report)."""
    ranked = families.ranked(healths, limits)
    out = ["", f"## Families of implementations ({language})", "",
           f"{len(ranked)} families of {limits.minimum}+ members ({limits.minimum_cloned}+ when two share a clone); "
           f"{len(families.past(healths, limits))} past the score limit {limits.score}.",
           "Smell = 3 x drift + 2 x (clones + concepts) + over-limit, each a count of DISTINCT shapes holding logic;",
           "score = round(100 x smell / max(judged, 10) + 20 x bypassing / wrapping), judged = the members less the scenario-data stubs.",
           "", "| family | score | smell | members (judged/prod/scenario) | clones | concepts | bypass | over-limit | drift | dominant | why | top members |",
           "|---|---|---|---|---|---|---|---|---|---|---|---|"]
    for h in ranked[:shown]:
        c = dict(h.components())
        dominant = h.dominant()
        out.append(f"| `{h.family.root.id}` | {h.score()} | {h.smell()} | {h.members} ({h.judged}/{h.production}/{h.scenario}) | "
                   f"{c['family-clones']} | {c['family-concepts']} | {c['family-bypass']} | {c['family-over-limit']} | "
                   f"{c['family-drift']} | {component(dominant) if dominant else '-'} | {why(h)} | "
                   + ", ".join(f"{label(m)} {p}" for m, p in contributors(h)[:CONTRIBUTORS]) + " |")
    return out


def kind_of(t: TypeDef) -> str:
    return "production" if t.production else "test, scenario data" if t.scenario else "test"


def explained(healths: Sequence[Health], limits: Limits) -> List[str]:
    """One `family<TAB><root><TAB><what><TAB><where><TAB><detail>` line for each finding behind a measured family (the lines
    scripts/ratchet-explain family <root> reads, as quality.FamilyReport writes them)."""
    out: List[str] = []
    for h in families.ranked(healths, limits):
        key = h.family.root.id

        def line(what: str, where: str, detail: str) -> None:
            out.append(f"family\t{key}\t{what}\t{where}\t{detail}")
        dominant = h.dominant()
        line("score", h.family.root.where, f"{h.score()}: smell {h.smell()} over {h.judged} judged of {h.members} members "
             f"({h.production} production, {h.scenario} scenario-data stubs), bypass {len(h.bypassing)} of {len(h.wrapping)} wrappers; "
             + ", ".join(f"{component(k)} {c:.0f}" for k, c in h.contributions()))
        line("dominant", h.family.root.where, f"{component(dominant) if dominant else 'none'}: {why(h)}")
        for m, p in contributors(h)[:CONTRIBUTORS]:
            line("contributor", m.where, f"{label(m)} ({kind_of(m)}): {p} points")
        explain_findings(h, line)
    return out


def explain_findings(h: Health, line: Callable[[str, str, str], None]) -> None:
    """The bases, members, clones, concepts, bypasses, methods past a limit and drift behind a family."""
    forwarding = {b.id for b in h.forwarding}
    for b in h.family.bases:
        line("forwarding-base" if b.id in forwarding else "base", b.where, b.id)
    for m in h.family.members:
        line("member", m.where, f"{label(m)} ({kind_of(m)})")
    for c in h.clones:
        line("clone", " ".join(f"{t.path}:{a}-{b}" for t, a, b in c.copies), f"{c.tokens} tokens over {len(c.members)} members")
    for k in h.concepts:
        line("concept", " ".join(f"{t.path}:{helper.line}" for t, helper in k.copies), f"{k.name} in {len(k.members)} members")
    for b in h.bypassing:
        line("bypass", b.where, f"{label(b)} wraps the family's type but does not reach " + " / ".join(f.name for f in h.forwarding))
    for m, o in h.over_limit:
        line("over-limit", f"{m.path}:{o.line}", f"{label(m)}.{o.name}: {o.what}")
    for d in h.drifting:
        line("drift", " ".join(f.where for f in d.fakes), f"{d.shape}: " + ", ".join(label(f) for f in d.fakes) +
             " (test) copy " + ", ".join(label(p) for p in d.production) + " (production)")


# ── the families kept on purpose ──

JS_EXTENSIONS = (".js", ".mjs", ".cjs", ".jsx", ".ts", ".mts", ".cts", ".tsx")


def language_of(key: str) -> str:
    """A family key's language: "js" for a JS/TS source's root (`<path>:<name>`), else "py"."""
    return "js" if key.split(":", 1)[0].endswith(JS_EXTENSIONS) else "py"


def excepted(table_text: str) -> Set[str]:
    """The roots test/resources/family-exceptions.tsv keeps."""
    return {key for kind, key in exemptions.parse(table_text) if kind == "family"}


def left_to_table(measured: Sequence[Row], table_text: str) -> List[Row]:
    """The rows the ratchet holds: a kept family's rows, its components too, are the table's."""
    kept = excepted(table_text)
    return [r for r in measured if r[0] == "limit" or r[1] not in kept]


def table_problems(healths: Sequence[Health], table_text: str, judged: Callable[[str], bool], ranges: Sequence[str]) -> List[str]:
    """Why the table refuses this language's families (exemptions.refusals: a row's date or why, a family off its row's limit or
    gone, a row added or loosened without `Design:`), the keys of other languages left to their own check."""
    scores: Mapping[Tuple[str, str], float] = {("family", h.family.root.id): float(h.score()) for h in healths
                                                if h.family.root.id in excepted(table_text)}
    return exemptions.refusals(TABLE, table_text, scores, ranges, judged)


def held(healths: Sequence[Health], limits: Limits, kept: str) -> List[Row]:
    """The family rows a language's ratchet holds: each past the limit (its limit rows aside), a kept family's left to its table."""
    return left_to_table([r for r in rows(healths, limits) if r[0] != "limit"], kept)


class Said(NamedTuple):
    report: str          # the ranked families, markdown
    explained: str       # the `family` lines scripts/ratchet-explain reads
    lines: List[str]     # each family past the limit, each problem of the families kept on purpose
    refused: bool        # the families kept on purpose refuse the measure


def said(healths: Sequence[Health], limits: Limits, kept: str, ranges: Sequence[str], language: str) -> Said:
    """What a language's families say: the report, the explanation, the lines to print and the kept families' verdict."""
    problems = table_problems(healths, kept, lambda key: language_of(key) == language, ranges)
    return Said("\n".join(report(healths, limits, {"py": "Python", "js": "JS/TS"}[language])) + "\n",
                "".join(f"{line}\n" for line in explained(healths, limits)),
                past_lines(healths, limits) + [f"{EXCEPTIONS}: {p}" for p in problems], bool(problems))
