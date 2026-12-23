"""EVERY CHECK, by name (pre_push_checks.Processes starts them, scripts/pre_push.py --check answers one):
the light checks (pre_push_light), the script self-tests (pre_push_scripttests), the sbt check (pre_push_sbt), the
identity area (pre_push_area), the flip backlog, the identity drift check and the heavy rows (pre_push_heavy). A name
not here is no check (exit 127)."""
from __future__ import annotations

from typing import Dict

from pre_push_hook.checks import pre_push_area as area
from pre_push_hook.checks import pre_push_heavy as heavy
from pre_push_hook.checks import pre_push_light as light
from pre_push_hook.checks import pre_push_sbt as sbt
from pre_push_hook.checks import pre_push_scripttests as scripttests
from pre_push_hook.checks.pre_push_check import Light

CHECKS: Dict[str, Light] = {
    "eslint": light.eslint,
    "jsquality": light.jsquality,
    "pyquality": light.pyquality,
    "drift": light.drift,
    "snapshot": light.snapshot,
    "dashboards": light.dashboards,
    "metricalerts": light.metricalerts,
    "actionlint": light.actionlint,
    "shellcheck": light.shellcheck,
    # A NEW CHECK GATES ONLY ONCE IT HAS BEEN GREEN (the header's `newchecks`): scripts/ci/gating_checks.py lint
    "newchecks": light.python_tool("newchecks", "scripts/ci/gating_checks.py", "lint"),
    # THE EXTERNAL SCHEDULER'S SCHEDULE IS THE WORKFLOWS' OWN CRONS (the header's `schedules`)
    "schedules": light.python_tool("schedules", "infra/nix/files/scheduled_dispatch.py", "check"),
    "catalogue": light.catalogue,
    "allowlists": light.commit_rules("allowlists"),
    "driftguards": light.commit_rules("driftguards"),
    "puremove": light.puremove,
    "stampcarry": light.stampcarry,
    "judgements": light.judgements,
    "ios": light.ios,
    "mobilequality": light.mobilequality,
    "configquality": lambda c: light.python_report(c, "configquality", "scripts/config-quality-report"),
    # the owner, 2026-12-01: no trailer admits a `synchronized`
    "nosync": lambda c: light.python_report(c, "nosync", "scripts/nosync-report"),
    "shellgate": light.shellgate,
    # the owner, 2026-12-06: a new estimate with no probe is refused
    "estimates": lambda c: light.python_report(c, "estimates", "scripts/ci/estimate_lint.py"),
    # the owner, 2026-12-23: one concept written twice is refused (scripts/concept-gate; no trailer admits a rise)
    "concepts": lambda c: light.python_report(c, "concepts", "scripts/concept-gate", "check"),
    # the owner's living docs name no missing path: scripts/ci/doc_refs.py (the header's `docrefs`)
    "docrefs": light.docrefs,
    "scripttests": scripttests.scripttests,
    "sbt": sbt.sbt,
    "identity": area.identity,
    "flipbacklog": heavy.flipbacklog,
    "identitydrift": heavy.identitydrift,
    "itrest": heavy.itrest,
    "itidentity": heavy.itidentity,
    "e2ecorpus": heavy.e2ecorpus,
}
