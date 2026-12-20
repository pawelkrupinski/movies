"""THE ONE WAY THIS REPOSITORY'S DESIGN TOOLS REACH THE SHARED LIBRARY (vendor/ratchets): design_check.py and naming_lint.py are
the library's gates under their old names, and exception_tables.py reads the library's design trailers. The repository's root is the
default `--root`, the library's own default being the working directory."""
from __future__ import annotations

import importlib
import os
import sys
from types import ModuleType
from typing import List

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.join(ROOT, "scripts", "ratchets_lib"))
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)


def library(name: str) -> ModuleType:
    """The library's module `ratchets.<name>`."""
    return importlib.import_module(f"ratchets.{name}")


def main(name: str, argv: List[str]) -> int:
    """The library's gate `ratchets.<name>`, run over this repository unless `--root` says another."""
    return int(library(name).main(argv if "--root" in argv else [*argv, "--root", ROOT]))
