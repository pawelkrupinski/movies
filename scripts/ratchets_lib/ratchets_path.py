"""THE SHARED RATCHETS LIBRARY ON THE PATH (vendor/ratchets, vendored at a release tag: scripts/ratchets_library.py): the one place a
script of this repository makes `import ratchets` work.

    import ratchets_path
    ratchets_path.enable()
    from ratchets import gate_base

A checkout without the vendored tree has no package: that is exit 2 (could not measure), never an ImportError traceback and never a
pass. The library's parity run points $RATCHETS_LIBRARY_PYTHON at another release's `python/` (bin/library-parity's "before")."""
from __future__ import annotations

import os
import sys
from typing import Mapping, Optional

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
VENDOR = "vendor/ratchets"
OVERRIDE = "RATCHETS_LIBRARY_PYTHON"  # a directory holding the `ratchets` package instead of the vendored one


def package_directory(env: Mapping[str, str], root: str = ROOT) -> str:
    """The directory holding the `ratchets` package: the override when set, else the vendored `python/`."""
    return env.get(OVERRIDE) or os.path.join(root, VENDOR, "python")


def has_package(directory: str) -> bool:
    return os.path.isdir(os.path.join(directory, "ratchets"))


def process_environment() -> Mapping[str, str]:
    return os.environ


def enable(env: Optional[Mapping[str, str]] = None, root: str = ROOT) -> None:
    """Puts the library's package on sys.path; exits 2, saying how to restore it, when the vendored tree is not there."""
    directory = package_directory(process_environment() if env is None else env, root)
    if not has_package(directory):
        print(f"{VENDOR} has no python/ratchets, so the shared ratchets cannot run: `git checkout -- {VENDOR}` or "
              "`scripts/ratchets-library sync <tag>`", file=sys.stderr)
        raise SystemExit(2)
    sys.path.insert(0, directory)
