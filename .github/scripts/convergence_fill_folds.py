"""convergence_fill.py's `gaps` (the newest refetch list, less what an origin refused lately) and `fold` (a pair's fills
folded into one past CONVERGENCE_FILL_FOLD_AT), over the fill tool's own release reads and writes."""
from __future__ import annotations

import io
import os
import re
import sys
from typing import Iterable, List, Mapping, Optional, Protocol, Set

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts/lib"))
import convergence_release  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class Release(Protocol):
    """What these steps need of convergence_fill.py's Fill."""
    env: Mapping[str, str]
    runner: tool_process.Runner
    files: Files

    def tag(self) -> str: ...

    def say(self, line: str) -> None: ...

    def named(self, prefix: str, code: str, corpus: str, ext: str) -> List[str]: ...

    def assets(self) -> Optional[List[str]]: ...

    def download(self, *args: str, quiet: bool = False, attempts: Optional[str] = None) -> bool: ...

    def unpack(self, stage: str, *fills: str) -> int: ...

    def pack(self, directory: str, archive: str) -> int: ...

    def quietly(self) -> "Release": ...


def last_fold(names: List[str]) -> Optional[int]:
    """Where the newest fold is among the pair's fills, None when it has none."""
    folds = [i for i, n in enumerate(names) if n.endswith("-folded.tar.zst")]
    return folds[-1] if folds else None


def from_fold(names: List[str]) -> List[str]:
    """The fills a leg lays: from the newest fold on (every fill when there is none)."""
    return [n for n in names[last_fold(names) or 0:] if n]


def count_tabbed(lines: Iterable[str]) -> int:
    """`grep -c <tab>`: the lines holding a tab."""
    return sum(1 for line in lines if "\t" in line)


def file_lines(files: Files, path: str) -> List[str]:
    """The file's lines as `open(path)` iterates them: universal newlines, each ending in "\n"."""
    return list(io.TextIOWrapper(io.BytesIO(files.read_bytes(path)), encoding="utf-8"))


def tabbed(files: Files, path: str) -> int:
    return count_tabbed(file_lines(files, path))


def keys_of(text: str) -> Set[str]:
    """The first column of every tabbed line."""
    return {line.split("\t")[0] for line in text.splitlines() if "\t" in line}


def refused_keys(files: Files, path: str) -> Set[str]:
    return keys_of(files.read_text(path))


def without_keys(lines: Iterable[str], keys: Set[str]) -> List[str]:
    """The lines whose first column is not one of `keys`."""
    return [line for line in lines if line.split("\t")[0].rstrip("\n") not in keys]


def kept_fills(env_value: Optional[str]) -> int:
    """How many later fills must list a gap without it before it is asked again (4 unset or empty; 0 keeps none)."""
    return int(env_value or 4)


def newest_of(lists: List[str]) -> str:
    return lists[-1] if lists else ""


def last_refused(names: List[str], kept: int) -> List[str]:
    return names[-kept:] if kept else []


def fold_threshold(env_value: Optional[str]) -> int:
    """Fills a pair may hold since its last fold before the next one folds them (12 unset or empty)."""
    return int(env_value or 12)


def before_fold(names: List[str]) -> List[str]:
    """Everything before the PREVIOUS fold, which holds it: what the next fold deletes ([] when no fold exists)."""
    previous = last_fold(names)
    return [] if previous is None else names[:previous]


def skip_refused(fill: Release, out: str, refused: List[str], kept: int) -> None:
    """A gap an origin refused is asked again only once `kept` later fills published lists without it -- never every
    run through paid egress."""
    skip = f"{out}.refused"
    files = fill.files
    files.write_text(skip, "")
    for listed in refused:
        if fill.download("release", "download", fill.tag(), "--pattern", listed, "--output", f"{skip}.part", "--clobber",
                         quiet=True):
            files.append_text(skip, files.read_text(f"{skip}.part"))
    if files.size(skip) == 0:
        return
    before = tabbed(files, out)
    keys = refused_keys(files, skip)
    files.write_text(out, "".join(without_keys(file_lines(files, out), keys)))
    sys.stderr.write(f"::notice::skipping {before - tabbed(files, out)} gap(s) an origin refused in the last {kept} fill(s)\n")


def gaps(fill: Release, code: str, corpus: str, out: str) -> int:
    lists = fill.named("refetch", code, corpus, "tsv")
    newest = newest_of(lists)
    kept = kept_fills(fill.env.get("CONVERGENCE_FILL_REFUSED_KEPT"))
    refused = last_refused(fill.named("refused", code, corpus, "tsv"), kept)
    fill.files.write_text(out, "")
    # a list that cannot be read is no gaps this time -- the next leg's fill reads it again
    if newest and fill.download("release", "download", fill.tag(), "--pattern", newest, "--output", out, "--clobber",
                                quiet=True):
        sys.stderr.write(f"::notice::{newest} lists {tabbed(fill.files, out)} fetchable gap(s)\n")
        skip_refused(fill, out, refused, kept)
    fill.say(str(tabbed(fill.files, out)))
    return 0


def fold_name(code: str, corpus: str, newest: str) -> str:
    """Under the newest fill's run id and attempt, so the fold sorts after every fill it holds."""
    run_id = re.sub(rf"^fill-{code}-{corpus}-([0-9]+).*", r"\1", newest)
    attempt = re.match(rf"^fill-{code}-{corpus}-[0-9]+-([0-9]+)([-.].*)?$", newest)
    return f"fill-{code}-{corpus}-{run_id}-{attempt.group(1) if attempt else 0}-folded.tar.zst"


def publish_fold(fill: Release, work: str, laid: List[str], fold: str, code: str, corpus: str) -> bool:
    quiet = fill.quietly()  # the unpack's and the pack's own lines set aside (`> /dev/null`)
    if quiet.unpack(os.path.join(work, "tree"), *laid) != 0:
        fill.say(f"::warning::could not restore pair {code}-{corpus}'s fills to fold them")
        return False
    if quiet.pack(os.path.join(work, "tree"), os.path.join(work, fold)) != 0:
        return False
    # A name is never replaced: an upload refused because a concurrent fold published this very name is that fold done
    upload = fill.runner.capture(tool_process.Command(
        [convergence_release.GH_RELEASE, "upload", fill.tag(), os.path.join(work, fold)], fill.env))
    if upload.code != 0 and fold not in (fill.assets() or []):
        fill.say(f"::warning::could not publish {fold}")
        return False
    return True


def fold(fill: Release, code: str, corpus: str) -> int:
    at = fold_threshold(fill.env.get("CONVERGENCE_FILL_FOLD_AT"))
    names = fill.named("fill", code, corpus, r"tar\.zst")
    laid = from_fold(names)
    if len(laid) <= at:
        fill.say(f"pair {code}-{corpus}: {len(laid)} fill(s) since its last fold, at most {at} -- not folded")
        return 0
    name = fold_name(code, corpus, laid[-1])
    with fill.files.scratch("fold-") as work:
        if not publish_fold(fill, work, laid, name, code, corpus):
            return 1
    fill.say(f"folded {len(laid)} fill(s) of pair {code}-{corpus} into {name}")
    # Everything before the PREVIOUS fold: that fold holds it, and stays for the legs that listed before this one.
    stale = before_fold(names)
    for asset in stale:
        fill.runner.capture(tool_process.Command([convergence_release.GH_RELEASE, "delete-asset", fill.tag(), asset, "-y"],
                                                 fill.env))
    if stale:
        fill.say(f"deleted {len(stale)} fill(s) the fold before it holds")
    return 0
