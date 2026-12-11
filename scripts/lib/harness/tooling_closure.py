"""THE TOOLING CLOSURE (scripts/lib; the same import graph as sandbox_closure.py): the files a tool's cache and verdict keys
are hashed over -- identity-what-if's published verdicts, identity-measure's result cache -- read from the tool's own `import`
lines instead of listed by hand, so splitting a tool into modules, or a new import, needs no edit to a file list.

  own_files(files, root, entries, extra=()) -> [relative path]
      every repository module the entry points and `extra` import, transitively -- the tool's own `scripts/` modules AND
      the `scripts/lib` and `scripts/ci` modules it runs on (identity_judgements, identity_takes, identity_tooling...), whose
      change changes what the tool does as much as its own -- with `extra` itself: the files no import reaches (the shell
      entry, a script the tool runs as a process, a workflow), whose own imports are followed too; a root this checkout
      lacks is left out. Sorted, so the order is the names' own. Only the closure: a scripts/lib module the tool never imports leaves the key alone.

The key was versioned twice: when the hand lists went (a hash over the sorted closure, not a hand-ordered list), and on
2026-12-12 when the closure stopped at `scripts/` and missed the lib and ci modules the tools import. Each time every key
differs from before, and a cached verdict or result of the earlier tooling is simply not found again (one miss each)."""
from __future__ import annotations

from typing import Iterable, List

from harness import sandbox_closure
from seams import tool_files


def own_files(files: tool_files.Files, root: str, entries: Iterable[str], extra: Iterable[str] = ()) -> List[str]:
    """The files the tool's key covers in the checkout at `root` (see the module's header), as paths from the repository root."""
    roots = [*entries, *extra]
    present = [p for p in roots if files.is_file(f"{root}/{p}")]
    reached = sandbox_closure.closure(lambda p: files.read_text(f"{root}/{p}"), lambda p: files.is_file(f"{root}/{p}"), present)
    return sorted(set(reached))
