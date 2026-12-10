"""THE VALUES of infra/bin/backtest-alerts-local: which names the cache holds, which generation is newest, what a failed
rsync says, which files and blocks a prune drops, what the snapshot's pull.json holds and what the sync prints. No IO."""
import datetime
import re
from typing import Any, Dict, Iterable, List, Optional, Set, Tuple

from backtest_local_binary import SyncError

GENERATION = re.compile(r"^\d{8}T\d{6}Z$")
ULID = re.compile(r"^[0-9A-HJKMNP-TV-Z]{26}$")
GIB = 1024 ** 3


def ulids_in(names: Iterable[str]) -> Set[str]:
    return {name for name in names if ULID.match(name)}


def generations_in(names: Iterable[str]) -> List[str]:
    return sorted(name for name in names if GENERATION.match(name))


def meta_ulids(names: Iterable[str]) -> Set[str]:
    """The ulids whose `<ulid>.json` meta the cache holds."""
    return {name[:-5] for name in names if name.endswith(".json")}


def newest_pulled(names: Iterable[str], pulled: Set[str], root: str) -> str:
    """The newest generation among `names` that has its pull.json (`pulled`); the cache holding none is an error."""
    found = sorted(name for name in names if GENERATION.match(name) and name in pulled)
    if not found:
        raise SyncError("the cache %s holds no generation: run once without --offline" % root)
    return found[-1]


def rsync_failure(args: Tuple[str, ...], code: int, stderr: Optional[str]) -> str:
    """What a failed rsync says, nothing when it succeeded."""
    if code == 0:
        return ""
    return "rsync %s exited %d: %s" % (" ".join(args), code, (stderr or "").strip()[-600:])


def read_only_mode(mode: int) -> int:
    return mode & ~0o222


def files_of(walked: Iterable[Tuple[str, List[str], List[str]]]) -> List[str]:
    """The file paths of an `os.walk`'s rows."""
    return [root + "/" + name for root, _dirs, names in walked for name in names]


def stale_lists(names: Iterable[str]) -> List[str]:
    return [name for name in names if name.startswith(".files-")]


def meta_files(ulids: Iterable[str]) -> List[str]:
    return ["%s/meta.json" % ulid for ulid in ulids]


def unknown_blocks(blocks: Iterable[str], known: Set[str]) -> List[str]:
    return [ulid for ulid in blocks if ulid not in known]


class Pruned:
    """What the newest generations no longer list: the blocks, metas and generations to drop."""

    def __init__(self, blocks: List[str], metas: List[str], generations: List[str]) -> None:
        self.blocks, self.metas, self.generations = blocks, metas, generations


def prune_plan(generations: List[str], listed_by: Dict[str, Set[str]], held: Set[str], metas: Iterable[str], keep: int) -> Pruned:
    """What to drop when only the newest `keep` generations (of `generations`, as named, sorted) are kept."""
    listed: Set[str] = set()
    for generation in generations[-keep:]:
        listed |= listed_by[generation]
    return Pruned(sorted(held - listed), [name for name in metas if name.endswith(".json") and name[:-5] not in listed],
                  generations[:-keep])


def pull_document(pulled_at: Any, generation: str, ulids: List[str], metas: List[Dict[str, Any]]) -> Dict[str, Any]:
    """The pull.json of a snapshot whose range is THESE blocks'."""
    return {"pulled_at": pulled_at, "generation": generation, "blocks": ulids,
            "min_time": min(m["minTime"] for m in metas) / 1000.0, "max_time": max(m["maxTime"] for m in metas) / 1000.0}


def sync_summary(generation: str, needed: int, missing: int, copied: int, window: Tuple[str, str], seconds: float,
                 version: str) -> str:
    return ("sync: generation %s, %d block(s) (%d copied, %.2f GB), %s .. %s, in %.0f s; prometheus %s"
            % (generation, needed, missing, copied / GIB, window[0], window[1], seconds, version))


def venv_refusal(code: int, stderr: str) -> str:
    return "" if code == 0 else "cannot build the PyYAML venv: %s" % stderr.strip()[-400:]


def iso(millis: float) -> str:
    return datetime.datetime.fromtimestamp(millis / 1000.0, datetime.timezone.utc).strftime("%Y-%m-%dT%H:%MZ")


def window_of(metas: Dict[str, Any], needed: List[str]) -> Tuple[str, str]:
    """The first and last minute the needed blocks cover."""
    return iso(min(metas[u]["minTime"] for u in needed)), iso(max(metas[u]["maxTime"] for u in needed))
