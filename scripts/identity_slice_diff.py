"""The takes of identity slices at two refs, compared (scripts/identity-slice): every listing whose final take moved, with
its identity-judgements.tsv verdict at each ref, and the moves tallied — CURED (a WRONG take gone), LOST (a RIGHT take gone),
NEW-WRONG (a take now WRONG), and the unjudged moves. The buckets are scripts/ci/identity_takes.py's `outcome`, shared with the identity
takes check's reading of a move.

    python3 identity_slice_diff.py BASE.tsv HEAD.tsv BASE_NAME HEAD_NAME

Each TSV is scripts.IdentitySlice's `--out` (header: selector key venue rawTitle film title basis confidence model rules
blocker runnerUp verdict explanation); the verdicts are its `verdict` column, judged by the slice itself."""
import os
import sys
from typing import Any, Dict, List, Optional, Sequence, Tuple

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), part) for part in ("ci", "lib")]
from identity_takes import OUTCOMES, Record, outcome, table  # noqa: E402
from seams.tool_files import Files  # noqa: E402


def read(files: Files, path: str) -> Dict[str, Record]:
    return {r["key"]: r for r in table(files, path)}


def classify(a: Optional[Dict[str, str]], b: Optional[Dict[str, str]]) -> str:
    """What a listing's move from take `a` to take `b` (rows; None when the slice did not decide it) did, by the verdicts
    the slice gave each."""
    return outcome(a["verdict"] if a else "-", b["verdict"] if b else "-")


def take(r: Optional[Dict[str, str]]) -> str:
    if r is None:
        return "not decided"
    title = f" '{r['title']}'" if r["title"] else ""
    return f"{r['film']}{title} via {r['basis']} [{r['verdict']}]"


def print_move(a: Optional[Dict[str, str]], b: Optional[Dict[str, str]]) -> None:
    """A moved listing: its venue and title, the take it left and the one it took, and the slice's explanation."""
    r = a or b or {}
    print(f"  {r['venue']} | {r['rawTitle']}: {take(a)} -> {take(b)}")
    why = (b or r)["explanation"]
    if why:
        print(f"      {why[:220]}")


def main(argv: Sequence[str], files: Files) -> int:
    if len(argv) != 4:
        print("usage: identity_slice_diff.py BASE.tsv HEAD.tsv BASE_NAME HEAD_NAME", file=sys.stderr)
        return 64
    base, head, base_name, head_name = read(files, argv[0]), read(files, argv[1]), argv[2], argv[3]
    keys = sorted(set(base) | set(head))
    moves = [(k, base.get(k), head.get(k)) for k in keys
             if (base.get(k) or {}).get("film") != (head.get(k) or {}).get("film")]
    print(f"\n{len(keys)} listing(s) decided; {len(moves)} moved between {base_name} and {head_name}")
    tally = {kind: print_outcome(kind, [m for m in moves if classify(m[1], m[2]) == kind]) for kind in OUTCOMES}
    print("\nTALLY " + ", ".join(f"{k} {v}" for k, v in tally.items()))
    return 0


def print_outcome(kind: str, of_kind: List[Tuple[Any, ...]]) -> int:
    """The moves of one outcome kind, headed by it; how many there are."""
    if of_kind:
        print(f"\n{kind.upper()} ({len(of_kind)}):")
        for _k, a, b in of_kind:
            print_move(a, b)
    return len(of_kind)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
