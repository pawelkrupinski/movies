"""WHAT A SPEC'S ROW SHOULD READ, from its observed reads (split out of lint_reads_trace.py, `--suggest`): the reads each
spec opened, a listed directory with a trailing /, over the tracked files, as the globs and names its lint-registry row
wants. Pure: it reads no file and runs no process."""
import collections
import os
import re
from typing import Dict, Iterable, List, Set, Tuple

GENERALISE_AT = 3
KIND_FAMILIES = {k: family for family in ((".yml", ".yaml"), (".scala", ".java"), (".js", ".mjs", ".ts"), (".sh", ".bash"))
                 for k in family}
COMPACT_AT = 5  # files a spec reads by name in one fixture directory: the directory read as `<dir>/*`
FIXTURES = re.compile(r"(^|/)(fixtures|resources)/")  # recorded data, never code
WHOLE_TREE_AT = 6  # top-level directories a spec walks whole for the same kinds of file: it reads those kinds anywhere
RESOLVING = re.compile(r"[^/]+(/src)?")  # `<module>`, `<module>/src`: what a `*/src/*/scala` glob lists to resolve  # modules (or configs) sharing the rest of a listed directory: the segment read as `*`


def ancestors(path: str) -> List[str]:
    parts = path.split("/")
    return ["/".join(parts[:i]) for i in range(1, len(parts))]


def _as_regex(pattern: str) -> "re.Pattern[str]":
    return re.compile(re.escape(pattern).replace(r"\*", "[^/]+") + "$")


def _shared_by_segment(out: Set[str], position: int) -> Dict[Tuple[str, ...], Set[str]]:
    """{the pattern with the segment at `position` as `*`: the segment values sharing the rest} of the `<m>/src/...` dirs."""
    shared: Dict[Tuple[str, ...], Set[str]] = collections.defaultdict(set)
    for d in out:
        parts = d.split("/")
        if len(parts) > 2 and parts[1] == "src":
            shared[tuple(parts[:position]) + ("*",) + tuple(parts[position + 1:])].add(parts[position])
    return shared


def _generalise_at(out: Set[str], position: int, tree: Iterable[str]) -> Set[str]:
    """`out` with the segment at `position` (0: the module, 2: the source config) read as `*` where GENERALISE_AT or more
    share the rest; a config only when every config of the tree the pattern names was walked."""
    def walked(d: str) -> bool:
        return any(_as_regex(o).match(x) for o in out for x in [d, *ancestors(d)])
    for key, values in _shared_by_segment(out, position).items():
        matches = _as_regex("/".join(key))
        if len(values) >= GENERALISE_AT and (position == 0 or all(walked(d) for d in tree if matches.match(d))):
            out = {d for d in out if not matches.match(d)} | {"/".join(key)}
    return out


def generalised(directories: Iterable[str], tree: Iterable[str]) -> Set[str]:
    """The walked directories with a module segment read as `*` once GENERALISE_AT or more modules share the rest
    (`<m>/src/main/scala` -> `*/src/main/scala`: a walk declared over a few modules' trees reads a little wider, never
    narrower -- but never `*/src`, every module's every tree), then a source config (`*/src/<config>/...`) read as `*`
    when every config of the tree the pattern names was walked (a test-tree scan stays one: no production change
    selects it)."""
    tree = list(tree)
    out = set(directories)
    for position in (0, 2):
        out = _generalise_at(out, position, tree)
    return out


def compacted(files: Iterable[str]) -> Set[str]:
    """Files read by name, a FIXTURE directory holding COMPACT_AT or more of them read as `<dir>/*`, then one holding
    GENERALISE_AT or more such as `<dir>/*` (a harness reading a venue's 117 recorded pages: its fixture tree, wider
    and never narrower). Code is never compacted: a spec reading six scripts by name reads no seventh, and a row
    widened to `scripts/*` would meet every other script change."""
    out = {p for p in files if FIXTURES.search(p)}
    return _compacted(out) | (set(files) - out)


def _compact_level(out: Set[str], at: int) -> Set[str]:
    """`out` with each directory holding `at` or more of its entries read as `<dir>/*`."""
    by_parent: Dict[str, Set[str]] = collections.defaultdict(set)
    for p in out:
        if "/" in p.rstrip("/*").rstrip("/"):
            by_parent[os.path.dirname(p[:-2] if p.endswith("/*") else p)].add(p)
    for parent, members in by_parent.items():
        if len(members) >= at and parent:
            out = (out - members) | {parent + "/*"}
    return out


def _compacted(files: Iterable[str]) -> Set[str]:
    out = _compact_level(_compact_level(set(files), COMPACT_AT), GENERALISE_AT)
    return {p for p in out if not any(p != q and q.endswith("/*") and p.startswith(q[:-1]) for q in out)}


def extension(path: str) -> str:
    return os.path.splitext(path)[1]


def _resolving(listed: Set[str]) -> Set[str]:
    """The directories listed only to resolve `*/src/*/scala`: a module's `<m>/src` and, when listed, its `<m>`."""
    resolving = {d for d in listed if re.fullmatch(r"[^/]+/src", d)}
    return resolving | {d.split("/")[0] for d in resolving if d.split("/")[0] in listed}


def _listed_roots(reads: List[str]) -> Set[str]:
    """The topmost directories a spec listed, less the module directories and `<m>/src` it listed only to resolve
    `*/src/*/scala` (SourceTrees) when it went deeper: what the walk read is, and a new module's tree is read by the `*`
    its row's module segment generalises to."""
    listed = {p.rstrip("/") for p in reads if p.endswith("/")}
    resolving = _resolving(listed)
    listed -= {d for d in resolving if any(q.startswith(d + "/") and q.rstrip("/") not in resolving for q in reads)}
    return {d for d in listed if not any(a in listed for a in ancestors(d))}


def _filters_by_kind(top: Set[str], read: Set[str], under: Dict[str, Set[str]], kinds: Set[str]) -> bool:
    """Whether a walk of `top` reading `kinds` left some file unread and read exactly those kinds' files under each
    directory it walked (a file filter seen), rather than every file or none by kind."""
    if not kinds or "" in kinds or all(read >= under[d] for d in top):
        return False
    return all(read & under[d] == {f for f in under[d] if extension(f) in kinds} for d in top)


def _kinds_read(top: Set[str], read: Set[str], under: Dict[str, Set[str]]) -> Set[str]:
    """The extensions a walk of `top` kept, or {""} when it read whole (no file left unread: no filter seen) or not by
    kind. A walk keeping some kinds of file reads, under every directory it walked, exactly those kinds' files there --
    `<dir>/*.<ext>`, a new file of another kind no read of it. A kind read is its family: a walk keeping `.yml` keeps
    `.yaml` (RepoFile.workflows), one keeping `.scala` may keep `.java`, though the tree holds none of the other today."""
    kinds = {extension(p) for d in top for p in read & under[d]}
    kinds = kinds if _filters_by_kind(top, read, under, kinds) else {""}
    return {k for kind in kinds for k in KIND_FAMILIES.get(kind, (kind,))}


def _globs(top: Set[str], kinds: Set[str], under: Dict[str, Set[str]]) -> List[str]:
    """`<dir>/*<kind>` for each walked directory and kind: a whole-tree walk (NoEnvLocalReadersSpec: every file of 13
    kinds, wherever it is) reads those kinds anywhere."""
    whole = kinds != {""} and len({d for d in top if "/" not in d}) >= WHOLE_TREE_AT
    dirs = {""} if whole else generalised(top, under)
    return sorted({(d + "/" if d else "") + "*" + kind for d in dirs for kind in kinds})


def _spec_reads(reads: List[str], under: Dict[str, Set[str]]) -> List[str]:
    """The reads one spec's row wants (`suggest`)."""
    top = _listed_roots(reads)
    read = {p for p in reads if not p.endswith("/")}
    by_name = compacted({p for p in read if not any(a in top for a in ancestors(p))})
    return _globs(top, _kinds_read(top, read, under), under) + sorted(by_name) or ["@code"]


def suggest(observed: Dict[str, List[str]], files: List[str]) -> Dict[str, List[str]]:
    """{spec: the reads its row wants} from {spec: observed reads} (a listed directory with a trailing /) over the
    tracked files. A listed directory is read as `<dir>/*` -- or as `<dir>/*.<ext>` for each extension the spec read
    anywhere, when what it read under every walked directory is exactly the files of those extensions there and it left
    some file unread (a walk keeping `.scala`; one reading every file it lists reads a new kind too)."""
    under: Dict[str, Set[str]] = collections.defaultdict(set)
    for f in files:
        for a in ancestors(f):
            under[a].add(f)
    return {spec: _spec_reads(reads, under) for spec, reads in observed.items()}
