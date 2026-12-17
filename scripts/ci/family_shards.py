#!/usr/bin/env python3
"""THE FAMILY EXPLORER'S ROWS (.github/workflows/identity-family-explorer.yml): how many shards each country's families
are split across, so each walk row stays under about 10 minutes (setup included) on a hosted runner.

The families are split by MEASURED COST, not by count (services.identity.FamilyConvergence.balance: longest first into the
lightest row, from test/resources/fixtures/family-costs-<cc>.tsv, the walk seconds the first cold run recorded); a family
of 64 or more listings -- the sampled tier, a handful of which cost most of a country's walk -- is walked with ORDERS
seeded arrival orders instead of 8, the orders changing every ISO week. The shard counts are the recorded costs at about
the recorded seconds that make about 6.5 minutes of a hosted runner's walk (the second cold run's ratios: DE 0.70, UK 0.77, PL 0.84, US 1.15). A family the costs do not name costs the average
of its members'.

  family_shards.py plan [--countries "de uk"] [--date YYYY-MM-DD]
        prints, for the workflow's plan job, `matrix=<json>`, `expect=<cc=n,...>`, `countries=<cc cc ...>` and `week=<ISO
        week number: the orders' salt>`; exit 2 on an unknown country
  family_shards.py costs --from DIR --out DIR
        rewrites <out>/family-costs-<cc>.tsv from the family-walks-<cc>.tsv files under DIR (a run's downloaded artifacts)

Tested by family_shards_test.py.
"""
import datetime
import json
import os
import sys
from typing import Any, Dict, Iterable, List, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import header_tsv  # noqa: E402

# country code -> shards; the order is the order the rows start in (the slowest first)
SHARDS = {"us": 11, "de": 11, "uk": 5, "pl": 2, "es": 1}
# the sampled tier's arrival orders a walk (FamilyConvergence's default is 8; at 8, then 2, four US rows took 20+ minutes)
ORDERS = 1


def plan(requested: Sequence[str]) -> Tuple[Dict[str, Any], str, str]:
    unknown = [c for c in requested if c not in SHARDS]
    if unknown:
        raise ValueError(f"unknown country code(s): {' '.join(unknown)} (known: {' '.join(SHARDS)})")
    codes = [c for c in SHARDS if not requested or c in requested]
    include = [{"code": c, "index": i, "shards": SHARDS[c], "name": f"{c} {i}/{SHARDS[c]}"}
               for c in codes for i in range(1, SHARDS[c] + 1)]
    return {"include": include}, ",".join(f"{c}={SHARDS[c]}" for c in codes), " ".join(codes)


def read_walk(path: str) -> Tuple[str, List[Dict[str, str]]]:
    """(country code, rows) of one family-walks-<cc>.tsv."""
    return os.path.basename(path)[len("family-walks-"):][:2], header_tsv.read(path)


def cost_files(walks: Iterable[Tuple[str, List[Dict[str, str]]]]) -> Dict[str, str]:
    """{country code: the text of its family-costs file}: each family's last row over the walks, families sorted."""
    rows: Dict[str, Dict[str, List[str]]] = {}
    for code, walked in walks:
        for row in walked:
            rows.setdefault(code, {})[row["family"]] = [row["family"], row["tier"], row["subsets"], row["seconds"]]
    return {code: "family\ttier\tsubsets\tseconds\n" + "".join("\t".join(families[f]) + "\n" for f in sorted(families))
            for code, families in rows.items()}


def costs(source: str, out: str) -> List[str]:
    """The cost files: family, tier, subsets and seconds of every walked family of a country, from its shards' walks."""
    paths = ci_machine.glob(os.path.join(source, "**", "family-walks-??.tsv"), recursive=True)
    texts = cost_files(map(read_walk, paths))
    for code, text in sorted(texts.items()):
        ci_machine.write_text(os.path.join(out, f"family-costs-{code}.tsv"), text, encoding="utf-8")
    return sorted(texts)


def _dated(argv: list[str]) -> tuple[datetime.date, list[str]]:
    """(the date `--date` names, else today; the arguments without that option)."""
    today = ci_machine.today()
    argv = list(argv)
    if "--date" in argv:
        i = argv.index("--date")
        today = datetime.date.fromisoformat(argv[i + 1])
        del argv[i:i + 2]
    return today, argv


def _is_costs_command(argv: list[str]) -> bool:
    return len(argv) == 5 and argv[0] == "costs" and argv[1] == "--from" and argv[3] == "--out"


def main(argv: List[str]) -> int:
    if _is_costs_command(argv):
        print(" ".join(costs(argv[2], argv[4])))
        return 0
    if not argv or argv[0] != "plan":
        print(__doc__, file=sys.stderr)
        return 2
    today, argv = _dated(argv)
    countries = argv[2].replace(",", " ").split() if len(argv) >= 3 and argv[1] == "--countries" else []
    try:
        matrix, expect, codes = plan(countries)
    except ValueError as e:
        print(f"family_shards.py: {e}", file=sys.stderr)
        return 2
    print(f"matrix={json.dumps(matrix, separators=(',', ':'))}")
    print(f"expect={expect}")
    print(f"countries={codes}")
    print(f"week={today.isocalendar()[1]}")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
