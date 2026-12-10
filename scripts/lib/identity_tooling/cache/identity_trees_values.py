"""THE VALUES of identity_trees.py: what a tool file's drop and a kept classpath depend on, decided from facts the tree's
reads already gave. No IO here."""
from __future__ import annotations

import enum
import os
from typing import Sequence


class Drop(enum.Enum):
    MISSING = "source file absent: said, and the drop goes on"
    UNCHANGED = "target already identical: left, its time kept"
    COPY = "target absent or different: copied whole"


def drop_of(source_exists: bool, target_identical: bool) -> Drop:
    if not source_exists:
        return Drop.MISSING
    return Drop.UNCHANGED if target_identical else Drop.COPY


def needs_touch(target_exists: bool, identical_to_seed: bool) -> bool:
    """A tool file differing from the seed's is made newer than the seed's classes, so it compiles."""
    return target_exists and not identical_to_seed


def classpath_kept(apart: object, seed_is_repo: bool, kept_text: str) -> bool:
    """Only the very sources of a compiled ref (0 files apart), from a seed that is not this checkout, with a classpath."""
    return apart == 0 and not seed_is_repo and bool(kept_text)


def build_targets(module_dirs: Sequence[str]) -> Sequence[str]:
    """The build directories to clone: the build definition's, each module's (<module>/src's parent) and the root's."""
    return ["project/target", *[os.path.basename(os.path.dirname(m)) + "/target" for m in sorted(module_dirs)], "target"]
