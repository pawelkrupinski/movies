"""THE VALUES of scripts/linux-tree-sync.py: what to do with one path, decided from the facts the tool read. No IO here."""
from __future__ import annotations

import enum


class Copy(enum.Enum):
    SKIP = "the target already matches: left alone, nothing new for the VM to cache"
    LINK = "a symlink: the target removed, the link made again"
    FILE = "a file: copied beside itself and renamed over"


def copy_of(is_link: bool, matches: bool) -> Copy:
    if matches:
        return Copy.SKIP
    return Copy.LINK if is_link else Copy.FILE


class Parent(enum.Enum):
    KEEP = "a real directory stands there"
    REPLACE = "something else stands there: removed, a directory made"
    MAKE = "nothing stands there: a directory made"


def parent_of(exists: bool, real_directory: bool) -> Parent:
    if not exists:
        return Parent.MAKE
    return Parent.KEEP if real_directory else Parent.REPLACE


class Removal(enum.Enum):
    TREE = "a real directory: removed whole"
    ENTRY = "a file or a link (a dangling one too): unlinked"
    NONE = "nothing there"


def removal_of(real_directory: bool, exists: bool) -> Removal:
    if real_directory:
        return Removal.TREE
    return Removal.ENTRY if exists else Removal.NONE
