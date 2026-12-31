"""THE ROWS A PROVEN RANGE ADDS (scripts/identity_stamp_carry.py): `carry_rows` and `write_rows` (a row, and its what-if's
record copied beside it), and `auto`, agentctl land's step after its rebase, which proves what the pushed range carries by
itself.

Imported by identity_stamp_carry.py, which has put scripts/, scripts/lib and scripts/ci on sys.path."""
from __future__ import annotations

import os
import re
from identity_stamp_carry_context import Context  # noqa: E402  (what the rows read, write and ask of git, made once by main)
from identity_stamp_carry_published import cached_verdict, diff_id, identity_cache, verdict_path  # noqa: E402
from identity_stamp_carry_proof import STAMPS, Row, covered, rows, sha_of, stamps_into  # noqa: E402
from identity_stamp_carry_ranges import RANGES, write_ranges  # noqa: E402  (THE QUEUE REWRITES)
from identity_stamp_carry_transfer import transfer_refusals  # noqa: E402  (THE REBASE TRANSFER)
from pure_move_git import Undecidable  # noqa: E402


def carry_rows(ctx: Context, proof: str, base: str, head: str, carried: set[str], before: dict[str, str],
               after: dict[str, str], table: str) -> list[Row]:
    """The rows a proven base..head adds to `table`: one a stamp the range moves and the proof carries, not held yet."""
    held = {(r.stamp, r.digest) for r in rows(ctx.read_text(table))}
    return new_carry_rows(proof, base, head, carried, before, after, held)


def new_carry_rows(proof: str, base: str, head: str, carried: set[str], before: dict[str, str], after: dict[str, str],
                   held: set[tuple[str, str]]) -> list[Row]:
    """The rows for the stamps the range moves that the proof carries and `held` (stamp, digest) lacks, each stamp said."""
    new = []
    for stamp in STAMPS:
        if before[stamp] == after[stamp]:
            print(f"{stamp}: unchanged by {base[:12]}..{head[:12]}, nothing to carry")
        elif stamp not in carried:
            print(f"{stamp}: a {proof} proof does not carry it: it bumps")
        elif (stamp, after[stamp]) in held:
            print(f"{stamp}: {after[stamp][:12]} is carried already")
        else:
            new.append(Row(stamp, after[stamp], before[stamp], proof, base, head))
            print(f"{stamp}: {after[stamp][:12]} carries {before[stamp][:12]}'s stamp ({proof} {base[:12]}..{head[:12]})")
    return new


def write_rows(ctx: Context, table: str, new: list[Row],
               ran: dict[tuple[str, str], tuple[str, str]] | None = None) -> list[str]:
    """Appends the rows to `table`, and copies each what-if row's record beside it (VERDICTS), bound to the row's diff by
    its patch-id: the files to commit. `ran` maps a row's (base, head) to the (base, head) the what-if ran under, when a
    rebase moved them (auto)."""
    if not new:
        return []
    ctx.files.append_text(table, "".join(r.line() + "\n" for r in new))
    written = [table, write_ranges(ctx, os.path.join(os.path.dirname(table), os.path.basename(RANGES)),
                                   {(r.base, r.head) for r in new})]
    for base, head in sorted({(r.base, r.head) for r in new if r.proof == "what-if"}):
        path = verdict_path(head, base)
        ran_base, ran_head = (ran or {}).get((base, head), (base, head))
        ctx.files.write_text(path, cached_verdict(ctx, ran_head, ran_base) + f"patch-id\t{diff_id(ctx, base, head)}\t{ran_head}\t{ran_base}\n")
        written.append(path)
    print(f"{len(new)} row(s) added to {table}: commit it with {', '.join(written[1:])}"
          " (the hook's stampcarry check proves each again)")
    return written


# What may move a stamp: the main code or resources of a module the stamps' closures walk (build.sbt's
# `IdentityRulesSources.Module`s: the identity module and what it is built on -- never web, worker or scrapers, which it
# cannot reach), build.sbt, or a file of project/ the stamps are made by (build.sbt's stamp task: what to digest, the
# digest, the carry) -- not the rest of project/, which measures or tests the code. A line of code changed (not only a
# comment or whitespace) in one: read from the diff alone, so it errs toward yes -- a yes is proven or left to bump.
DIGESTED_MODULES = ("identity", "common", "geodata", "base", "http")
STAMP_BUILD_FILES = ("project/IdentityRulesSources.scala", "project/SourceDigest.scala", "project/StampCarry.scala")
MAY_MOVE = re.compile(rf"^(({'|'.join(DIGESTED_MODULES)})/src/main/|build\.sbt$|{'|'.join(map(re.escape, STAMP_BUILD_FILES))}$)")
COMMENT_ONLY = re.compile(r"^[+-]\s*(//|\*|/\*|\*/|$)")


def digested_changes(ctx: Context, sha: str) -> list[list[str]]:
    """The name-status rows of `sha` that touch a path a stamp's digest reads."""
    changes = [line.split("\t") for line in ctx.git_text("diff-tree", "--no-commit-id", "--name-status", "-M", "-r", "--root", sha).splitlines()]
    return [c for c in changes if any(MAY_MOVE.match(p) for p in c[1:])]


def code_changed(ctx: Context, sha: str, paths: list[str]) -> bool:
    """Whether `sha` changes a line of code (not only a comment or whitespace) in `paths`."""
    diff = ctx.git_text("diff", "-w", f"{sha}^", sha, "--", *paths)
    return any(line[:1] in "+-" and not line.startswith(("+++", "---")) and not COMMENT_ONLY.match(line)
               for line in diff.splitlines())


def may_move(ctx: Context, sha: str) -> bool:
    changes = digested_changes(ctx, sha)
    if any(c[0] != "M" for c in changes):
        return True  # a file added, removed or moved: the digest keys each file by its path
    return bool(changes) and code_changed(ctx, sha, [c[1] for c in changes])


def range_verdict(ctx: Context, base: str, head: str) -> tuple[str, str] | None:
    """A recorded what-if (head0, base0) of the very change base..head -- the same diff by patch-id, whatever blobs and line
    numbers a main that moved elsewhere gave its context -- taken before a rebase moved its shas (agentctl land rebases
    after the lane ran it). Only where to look: its proof is of base0..head0's code, and stands for base..head only
    through THE REBASE TRANSFER (what_if_steps)."""
    wanted = diff_id(ctx, base, head)
    found = []
    for path in verdict_records(ctx):
        head0, _, base0 = os.path.basename(path)[:-4].partition("-")
        if wanted and all(is_commit(ctx, c) for c in (head0, base0)) and diff_id(ctx, base0, head0) == wanted:
            found.append((ctx.files.disk.mtime(ctx.files.path(path)), base0, head0))
    return max(found)[1:] if found else None


def verdict_records(ctx: Context) -> list[str]:
    """The paths of this machine's what-if records, `*-*.tsv` of the identity cache's directory (as glob matches: no hidden file)."""
    directory = os.path.join(identity_cache(ctx.env), "what-if-verdicts")
    names = ctx.files.list(directory, ".tsv") if ctx.files.is_dir(directory) else []
    return [os.path.join(directory, n) for n in names if "-" in n[:-4] and not n.startswith(".")]


def is_commit(ctx: Context, sha: str) -> bool:
    """Whether this clone holds the commit: a partial clone asks the remote for a missing one, seconds each, unless told not to."""
    return bool(re.fullmatch(r"[0-9a-f]{40}", sha)) and \
        ctx.git.call("cat-file", "-e", f"{sha}^{{commit}}", quiet=True, options=("--no-lazy-fetch",)).code == 0


def what_if_steps(ctx: Context, base: str, head: str, stamps: dict[str, dict[str, str]]) -> list[tuple[str, str, str, set[str]]]:
    """The one step a recorded what-if of the very diff proves, or none (saying why it proves nothing). A what-if taken on
    other commits (b..h, before the land's rebase) stands for base..head only through THE REBASE TRANSFER: the same
    patch and every stamp's digest equal at both bases and both heads, made here (into `stamps`); else nothing carries."""
    found = range_verdict(ctx, base, head)
    if not found:
        return []
    carried, why = covered(ctx, "what-if", *found)
    if carried and found != (base, head):
        why = rebased_refusals(ctx, found, base, head, stamps)
    if not why:
        return [("what-if", found[0], found[1], carried)]
    print(f"stamp carry: the recorded what-if {found[0][:12]}..{found[1][:12]} of this change proves nothing for "
          f"{base[:12]}..{head[:12]}: {'; '.join(why)}")
    return []


def rebased_refusals(ctx: Context, ran: tuple[str, str], base: str, head: str, stamps: dict[str, dict[str, str]]) -> list[str]:
    """THE REBASE TRANSFER from the what-if's commits `ran` (b, h) to the pushed base..head; a digest the build cannot
    make refuses (fail closed: the stamps bump)."""
    b, h = ran
    try:
        stamps_into(ctx, stamps, [b, h, base, head])
    except Undecidable as e:
        return [f"a digest could not be made, so nothing carries: {e}"]
    return transfer_refusals(diff_id(ctx, b, h), diff_id(ctx, base, head), stamps[b], stamps[base], stamps[h], stamps[head])


def pure_move_steps(ctx: Context, moving: list[str]) -> list[tuple[str, str, str, set[str]]] | None:
    """A step per commit that may move a stamp, each a pure move; None when one proves nothing."""
    steps: list[tuple[str, str, str, set[str]]] = []
    for c in moving:
        parent = ctx.git_text("rev-parse", f"{c}^").strip()
        carried, _ = covered(ctx, "pure-move", parent, c)
        if not carried:
            print(f"stamp carry: {c[:12]} {ctx.git_text('log', '-1', '--format=%s', c).strip()[:70]!r} may move a stamp and proves "
                  "nothing (no pure move, no whole what-if of the range): the push bumps its stamps")
            return None
        steps.append(("pure-move", parent, c, carried))
    return steps


def stamps_for(ctx: Context, steps: list[tuple[str, str, str, set[str]]], base: str, head: str,
               stamps: dict[str, dict[str, str]]) -> dict[str, dict[str, str]]:
    """`stamps` with each stamp set the steps (and, for a what-if, the pushed base and head) read."""
    stamps_into(ctx, stamps, [sha for _, b, h, _ in steps for sha in (b, h)] + ([base, head] if steps[0][0] == "what-if" else []))
    return stamps


def carried_rows(ctx: Context, steps: list[tuple[str, str, str, set[str]]], base: str, head: str, stamps: dict[str, dict[str, str]],
                 table: str) -> tuple[list[Row], dict[tuple[str, str], tuple[str, str]]]:
    """The rows every step adds, and where the what-if ran when a rebase moved it."""
    new: list[Row] = []
    ran: dict[tuple[str, str], tuple[str, str]] = {}
    for proof, b, h, carried in steps:
        if proof == "what-if":
            ran[(base, head)] = (b, h)  # THE REBASE TRANSFER held (what_if_steps): the pushed range's rows
            new += carry_rows(ctx, proof, base, head, carried, stamps[base], stamps[head], table)
        else:
            new += carry_rows(ctx, proof, b, h, carried, stamps[b], stamps[h], table)
    return new, ran


def commit_rows(ctx: Context, base: str, head: str, new: list[Row], steps: list[tuple[str, str, str, set[str]]], written: list[str]) -> None:
    ctx.git_text("add", *written)
    ctx.git_text("-c", "commit.gpgsign=false", "commit", "-q", "-m", f"Carry the identity stamps over {base[:10]}..{head[:10]}: {len(new)} proven row(s)\n\n"
        f"Written by scripts/identity-stamp-carry auto ({', '.join(sorted({p for p, *_ in steps}))}); the pre-push "
        "stampcarry check proves each row again.")
    print(f"stamp carry: committed {ctx.git_text('rev-parse', 'HEAD').strip()[:12]}")


def auto(ctx: Context, rng: str, table: str, commit: bool) -> int:
    """agentctl land's step after its rebase (scripts/land-before-queue): carry what the pushed range proves, by itself.
    The whole range by a recorded whole what-if of its very diff, else commit by commit by pure-move-check. One commit
    that may move a stamp and proves nothing bumps the head's stamps whatever the rest prove -- the head is what deploys,
    and its stamp is its chain's end -- so then nothing is built and no row written. A what-if taken before the land's
    rebase is written for the PUSHED commits only through THE REBASE TRANSFER (the same patch, every stamp's digest
    equal at both bases and heads), its record bound to that diff's patch-id: `verify` refuses a row citing a commit the push does not hold, and a record of another diff."""
    base, head = (sha_of(ctx, r) for r in rng.split("..", 1))
    commits = ctx.git_text("rev-list", "--reverse", "--first-parent", f"{base}..{head}").split()
    moving = [c for c in commits if may_move(ctx, c)]
    if not moving:
        print(f"stamp carry: no commit of {base[:12]}..{head[:12]} may move an identity stamp")
        return 0
    stamps: dict[str, dict[str, str]] = {}
    steps = what_if_steps(ctx, base, head, stamps) or pure_move_steps(ctx, moving)
    if not steps:
        return 0
    new, ran = carried_rows(ctx, steps, base, head, stamps_for(ctx, steps, base, head, stamps), table)
    written = write_rows(ctx, table, new, ran)
    if new and commit:
        commit_rows(ctx, base, head, new, steps, written)
    return 0
