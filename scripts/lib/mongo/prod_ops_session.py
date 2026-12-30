"""The prod-ops tools' one Touch ID, one tunnel (scripts/mongo_fcv.py, scripts/fleet_db_finish.py): a tool not yet under
the tunnel is replaced by scripts/with-prod-mongo.sh --both running it again with both URIs rewritten to the tunnel."""
from __future__ import annotations

import os
import sys
from typing import Callable, List, Mapping, NoReturn, Optional, Sequence

import tool_process

MONGOSH_AT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "local-mirror", "mongosh-at.sh")


def under_tunnel(env: Mapping[str, str], replace: Callable[[Sequence[str]], NoReturn], with_prod_mongo: str,
                 tool_file: str, argv: List[str]) -> None:
    """Returns when already tunnelled; else never (the process is replaced)."""
    if not env.get("PROD_OPS_TUNNELLED"):
        replace([with_prod_mongo, "--both", "env", "PROD_OPS_TUNNELLED=1", sys.executable, tool_file, *argv])


def last_line(text: str) -> str:
    """What mongosh printed last (it prints warnings first)."""
    lines = text.splitlines()
    return lines[-1] if lines else ""


class Mongosh:
    """mongosh through scripts/local-mirror/mongosh-at.sh as a URI of the environment (the tunnelled root or app user)."""

    def __init__(self, env: Mapping[str, str], runner: tool_process.Runner) -> None:
        self.env, self.runner = env, runner

    @staticmethod
    def real(env: Mapping[str, str]) -> "Mongosh":
        return Mongosh(env, tool_process.SubprocessRunner())

    def capture(self, uri: str, js: str, extra: Optional[Mapping[str, str]] = None) -> tool_process.Captured:
        command = tool_process.Command([MONGOSH_AT, uri, "--quiet", "--eval", js], {**self.env, **(extra or {})},
                                       stderr_through=True)
        return self.runner.capture(command)

    def as_root(self, js: str, extra: Optional[Mapping[str, str]] = None) -> str:
        """The last line mongosh printed as root; the tool ends with mongosh's status when it fails."""
        done = self.capture(self.env["MONGO_ROOT_URI"], js, extra)
        if done.code != 0:
            raise SystemExit(done.code)
        return last_line(done.stdout)

    def as_app(self, js: str) -> str:
        done = self.capture(self.env["MONGODB_URI"], js)
        return last_line(done.stdout or done.stderr)
