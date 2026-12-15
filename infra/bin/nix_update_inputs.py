"""Which flake inputs the weekly `nix-update` run moves."""

from __future__ import annotations

from typing import Any, Dict, List

# Moved by hand, never by that run: fleetkit is the code this fleet shares with bitcashier's, pinned to a tag, and a new
# tag is taken by somebody who has read what it changes on these hosts.
HAND_MOVED_INPUTS = {"fleetkit"}


def updated_inputs(lock: Dict[str, Any]) -> List[str]:
    """The names of flake.lock's own inputs `nix flake update` is given."""
    return sorted(set(lock["nodes"]["root"]["inputs"]) - HAND_MOVED_INPUTS)
