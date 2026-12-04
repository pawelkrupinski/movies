"""THE REBASE TRANSFER (the owner, 2026-12-04: "only if you can tighten it to guarantee no false negatives - no skipped
re-resolves when needed"): a what-if proves exactly the range it ran on, OLD (oldBase..oldHead: the lane's commits before
agentctl land's rebase, or the commits land wrote before the queue's picks rewrote them). It stands for another range,
NEW (newBase..newHead: the commits the push holds), only when BOTH hold exactly:

  1. THE SAME PATCH: `git patch-id --stable` of OLD's whole diff equals NEW's, and neither is empty. No tolerance: a
     commit added, dropped or edited, or a conflict resolved otherwise, is another patch.
  2. IDENTITY-EQUAL BASES: for EVERY stamp (identity-rules, venue-slot, agreement-rules -- not only the ones the proof
     carries), newBase's raw digest equals oldBase's, each made by the build over that commit's own tree (the stamps'
     own digest definition, `scripts/identity-stamp-carry stamps`; never inferred from which paths main's gained
     commits touched). Equal digests mean main's gained commits changed nothing any stamp hashes, so the old proof's
     code and the new one's are one. Where both heads' digests are at hand (auto, on the laptop) every one is held
     equal too.

Anything else -- a digest missing or not a sha-256 hex (it could not be made), an empty patch-id, any difference -- is a
refusal: no carry, and the stamps bump as an unproven change's do. Fail closed: this can only refuse a carry, never add
one, so it never skips a re-resolve a change needs. What a what-if can never vouch for (the drift harness, the title
rules, a module's resources, a store or codec, and venue-slot itself) is refused before this, by covered()
(identity_stamp_carry_proof.py), over the same patch.

Pure: the digests and patch-ids are read by the caller (auto: identity_stamp_carry_rows.py; the pre-push check:
identity_stamp_carry_verify.py) and handed in. Tested by identity_stamp_carry_transfer_test.py, and each guard's removal
by identity_stamp_carry_transfer_mutation_test.py."""
from __future__ import annotations

import re

STAMPS = ("identity-rules", "venue-slot", "agreement-rules")
DIGEST = re.compile(r"[0-9a-f]{64}")


def transfer_refusals(old_patch: str, new_patch: str, old_base: dict[str, str], new_base: dict[str, str],
                      old_head: dict[str, str] | None = None, new_head: dict[str, str] | None = None) -> list[str]:
    """Why a proof of OLD does not stand for NEW; [] only when both guards hold exactly."""
    why = patch_refusals(old_patch, new_patch)
    why += digest_refusals("base", old_base, new_base)
    if old_head is not None and new_head is not None:
        why += digest_refusals("head", old_head, new_head)
    return why


def patch_refusals(old_patch: str, new_patch: str) -> list[str]:
    """Guard 1: the same non-empty stable patch-id."""
    if not old_patch or not new_patch:
        return [f"a patch-id is missing (proven {old_patch[:12] or 'none'}, pushed {new_patch[:12] or 'none'})"]
    if old_patch != new_patch:
        return [f"the lane's patch changed (proven patch-id {old_patch[:12]}, pushed {new_patch[:12]})"]
    return []


def digest_refusals(side: str, old: dict[str, str], new: dict[str, str]) -> list[str]:
    """Guard 2: every stamp's digest readable on both sides, and equal."""
    why: list[str] = []
    for stamp in STAMPS:
        was, now = old.get(stamp, ""), new.get(stamp, "")
        if not DIGEST.fullmatch(was) or not DIGEST.fullmatch(now):
            why.append(f"{stamp}: a {side} digest could not be read (proven {was[:12] or 'none'}, pushed {now[:12] or 'none'})")
        elif was != now:
            why.append(f"{stamp}: the {side}s differ in what the stamp hashes (proven {was[:12]}, pushed {now[:12]})")
    return why
