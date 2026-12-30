"""The prod-ops tools' one Touch ID, one tunnel (scripts/mongo_fcv.py, scripts/fleet_db_finish.py): a tool not yet under
the tunnel is replaced by scripts/with-prod-mongo.sh --both running it again with both URIs rewritten to the tunnel."""
from __future__ import annotations

import sys
from typing import Callable, List, Mapping, NoReturn, Sequence


def under_tunnel(env: Mapping[str, str], replace: Callable[[Sequence[str]], NoReturn], with_prod_mongo: str,
                 tool_file: str, argv: List[str]) -> None:
    """Returns when already tunnelled; else never (the process is replaced)."""
    if not env.get("PROD_OPS_TUNNELLED"):
        replace([with_prod_mongo, "--both", "env", "PROD_OPS_TUNNELLED=1", sys.executable, tool_file, *argv])


def last_line(text: str) -> str:
    """What mongosh printed last (it prints warnings first)."""
    lines = text.splitlines()
    return lines[-1] if lines else ""
