"""What `bin/deploy` DECIDES from what it measured (infra/bin/deploy; unit-tested in infra/test/test_deploy.py): how to
reach a host, which closure to activate, whether the checkout may deploy, and whether the host came out of the switch
healthy. Nothing here reads the host, the checkout or the clock."""

from __future__ import annotations

import enum
import re
from typing import Any, List, Mapping, NamedTuple, Optional, Sequence, Set, Tuple

from tool_process import NOT_FOUND, TIMED_OUT  # (bin/deploy puts scripts/lib on the path before it imports this)

BOOT_CHAIN = ("kernel", "initrd", "kernel-modules", "systemd")


class Refused(Exception):
    """A deploy that must not go ahead. Exit 1."""


class Unmeasured(Exception):
    """Something could not be read. Exit 2 -- never the same as "nothing to do"."""


def command_failure(argv: Sequence[str], timeout: float, check: bool, code: int, stderr: str, stdout: str) -> Optional[str]:
    """Why a laptop command's answer is no measurement, or None: the runner says 127 and `<argv0>: command not found` for a
    program that is missing (a remote ssh's own exit 127 is the host's and a failure only when `check`), 124 for one past
    its bound, and `check` makes any other nonzero status a failure naming the last line it printed."""
    if code == NOT_FOUND and stderr == f"{argv[0]}: command not found\n":
        return f"{argv[0]} is not on PATH"
    if code == TIMED_OUT:
        return f"{' '.join(argv[:3])}... did not finish in {timeout}s"
    if check and code != 0:
        detail = (stderr + stdout).strip().splitlines()
        return f"{' '.join(argv[:4])} exited {code}" + (f": {detail[-1]}" if detail else "")
    return None


def staleness_verdict(behind: int, ahead: int, dirty: bool) -> Tuple[bool, str]:
    """(ok, message). Behind main is refused: deploying it rolls the host back. Ahead (an unpushed
    fix being tried) and dirty are allowed and SAID, because the revision on the host will say so."""
    if behind > 0:
        return False, (f"this checkout is {behind} commit(s) behind origin main: deploying it would "
                       "roll the host back. `git pull --ff-only origin main` first "
                       "(or --allow-stale for a deliberate rollback).")
    notes: List[str] = []
    if ahead:
        notes.append(f"{ahead} commit(s) ahead of origin main (not pushed)")
    if dirty:
        notes.append("uncommitted changes (the revision will be a -dirty one)")
    return True, "checkout: " + ("; ".join(notes) if notes else "at origin main")


def choose_target(host: str, address: str, ssh_g_hostname: str, ssh_user: str = "") -> str:
    """How to ssh to `host`. An alias NAMED LIKE THE HOST wins (`ssh -G` resolves it to some other
    hostname), because a bare IP can bind a restricted key (monitoring-1, borg-ovh-1). An alias that
    points somewhere OTHER than the flake's address is refused: the IP moved and the alias did not,
    so it would reach whatever machine holds the old address now."""
    if ssh_g_hostname and ssh_g_hostname != host:
        if address and ssh_g_hostname != address:
            raise Refused(f"ssh alias {host} points at {ssh_g_hostname} but the flake says {host} is "
                          f"{address}; fix ~/.ssh/config before deploying")
        return f"{ssh_user}@{host}" if ssh_user else host
    if not address:
        raise Unmeasured(f"no ssh alias {host} and the flake gives it no address")
    return f"{ssh_user}@{address}" if ssh_user else address


def choose_candidate(expected: str, expected_present: bool, pinned: str, pinned_rev: str,
                     same_tree: bool) -> Optional[Tuple[str, str]]:
    """(closure, why) to deploy, or None when nothing suitable is on the host.

    The closure this checkout evaluates to wins when it is there. Otherwise CI's PIN is used when it
    was built from a commit whose flake tree is IDENTICAL to this checkout's: staging runs only for
    commits that touch the flake's tree, and every other commit still changes `self.rev` -- so the
    exact closure of HEAD is usually never staged, while the pin is the same configuration stamped
    with the last commit that changed it."""
    if expected_present:
        return expected, "this checkout's closure"
    if pinned and pinned_rev and same_tree:
        return pinned, f"CI's staged closure, built from {pinned_rev[:12]} (same flake tree as HEAD)"
    return None


def boot_changes(facts: Mapping[str, Any]) -> List[str]:
    return [c for c in BOOT_CHAIN if facts.get(f"boot_{c}") == "differs"]


def unit_ok(fields: List[str]) -> bool:
    """ActiveState, Result, Type -> healthy? A oneshot that ran and exited is `inactive`+`success`."""
    active, result, kind = (fields + ["", "", ""])[:3]
    if active in ("active", "activating", "reloading"):
        return True
    return kind == "oneshot" and active == "inactive" and result == "success"


def _revision_problem(expected_rev: str, running_rev: str) -> List[str]:
    if expected_rev and running_rev != expected_rev:
        return [f"running revision is {running_rev or 'unknown'}, expected {expected_rev}"]
    return []


def _failed_problem(failed_before: Set[str], failed_after: Set[str]) -> List[str]:
    new_failed = sorted(failed_after - failed_before)
    return [f"newly failed units: {', '.join(new_failed)}"] if new_failed else []


def _unhealthy_problem(unit_fields: Mapping[str, List[str]]) -> List[str]:
    bad = sorted(u for u, f in unit_fields.items() if not unit_ok(f))
    if not bad:
        return []
    return ["not active after the switch: " + ", ".join(f"{u} ({' '.join(unit_fields[u]) or '?'})" for u in bad)]


def verify_verdict(candidate: str, now: str, expected_rev: str, running_rev: str,
                   failed_before: Set[str], failed_after: Set[str], unit_fields: Mapping[str, List[str]]) -> List[str]:
    """Problems, empty when the host runs the candidate, at the expected revision, with no unit
    newly failed and every started/restarted unit healthy."""
    running = [] if now == candidate else [f"/run/current-system is {now}, not {candidate}"]
    return (running + _revision_problem(expected_rev, running_rev) + _failed_problem(failed_before, failed_after)
            + _unhealthy_problem(unit_fields))


class SwitchOutcome(NamedTuple):
    status: Optional[int]   # switch-to-configuration's exit status; None: the unit ended without one
    journal: List[str]


def switch_ended(facts: Mapping[str, Any]) -> Optional[SwitchOutcome]:
    """The switch's outcome once the status poll shows it ended, None while it runs. The status file is written before
    the unit exits: a unit gone without one is a killed switch."""
    if "status" in facts:
        return SwitchOutcome(facts["status"], facts["journal"])
    if facts.get("state", "") in ("inactive", "failed"):
        return SwitchOutcome(None, facts["journal"])
    return None


def unfetched_checkout(allow_stale: bool) -> str:
    """The checkout line when origin main could not be fetched: said and passed with --allow-stale, else refused."""
    if allow_stale:
        return "checkout: NOT checked (fetch failed, --allow-stale)"
    raise Refused("could not fetch origin main to check this checkout is current")


def checkout_line(verdict: Tuple[bool, str], allow_stale: bool) -> str:
    """The checkout line from staleness_verdict's (ok, message): a stale one is refused unless --allow-stale, which
    says so."""
    ok, message = verdict
    if not ok and not allow_stale:
        raise Refused(message)
    return message if ok else "checkout: STALE, deployed anyway (--allow-stale): " + message


def launch_report(launched: str, unit: str, host: str) -> Tuple[str, Optional[str]]:
    """(what the launch session said, to print; why it did not start the unit, if it did not). The session's own lines
    come with four spaces; the `@@` marker lines are the script's, not shown."""
    marker = re.search(r"@@ LAUNCHED rc=(\d+)", launched)
    said = "".join(f"    {line}\n" for line in launched.splitlines() if not line.startswith("@@"))
    if marker is None or marker.group(1) != "0":
        return said, (f"systemd-run did not start {unit} on {host} "
                      f"({marker.group(0) if marker else 'no launch line'}); nothing was switched")
    return said + f"   switching in {unit} (detached: an ssh drop cannot stop it)\n", None


def switch_problem(unit: str, outcome: SwitchOutcome) -> Optional[str]:
    """What the switch's own result says is wrong; None when it exited 0."""
    if outcome.status == 0:
        return None
    what = (f"exited {outcome.status}" if outcome.status is not None
            else "ended without an exit status (killed?)")
    return f"switch-to-configuration in {unit} {what}"


class Step(enum.Enum):
    """What a deploy does once the preview is shown."""
    UP_TO_DATE = "the host already runs the closure"
    PREVIEW_ONLY = "no --apply: nothing switches"
    APPLY = "switch, then verify"


def after_preview(running: str, candidate: str, dry_rc: int, apply: bool) -> Step:
    """The step after the preview; a dry-activate that failed is refused, as what the switch would do is unknown."""
    if running == candidate:
        return Step.UP_TO_DATE
    if dry_rc != 0:
        raise Refused(f"dry-activate exited {dry_rc}: what the switch would do is unknown "
                      "(a held lock clears by itself; run the preview again)")
    return Step.APPLY if apply else Step.PREVIEW_ONLY


def applied_report(host: str, candidate: str, expected_rev: str, healthy_units: int, reboot: List[str],
                   problems: List[str]) -> Tuple[int, str]:
    """(exit status, what is printed) once the switch was followed and the host probed: the problems, or the verified line
    and the boot-chain components that still need a reboot."""
    if problems:
        return 1, "VERIFY FAILED:\n  " + "\n  ".join(problems)
    said = (f"verified: {host} runs {candidate}" + (f" at {expected_rev}" if expected_rev else "")
            + f"; {healthy_units} started/restarted unit(s) healthy; no unit newly failed.")
    if reboot:
        said += f"\nREBOOT OWED: {', '.join(reboot)} changed; the host still runs the old one."
    return 0, said
